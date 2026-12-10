# Changelog

## illumex 0.0.8.9008

Changed in
[`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md)
and
[`ilm_recode_errors_vec()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors_vec.md):

- A new argument, `drop_levels = TRUE`. For a factor, a level named in
  `errors` that no row of the column holds after the recoding is
  dropped, whether or not a row held it before; `drop_levels = FALSE`
  keeps it. A level that another row still holds is kept either way (a
  row outside `subset` or `ind` can hold it), and so is a level not
  named in `errors`. On a data frame,
  [`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md)
  used to keep the level that was recoded away; it now drops it by
  default, as
  [`ilm_recode_errors_vec()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors_vec.md)
  did.
- Mended: a `replacement` that was not yet a level of a factor became
  `NA`, with the warning “invalid factor level, NA generated”, when
  [`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md)
  recoded a column of a data frame or took `ind`. It is now added as the
  last level, as
  [`ilm_recode_errors_vec()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors_vec.md)
  did.

Mended in
[`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md):

- In `frequencies`, the “(missing)” row of a categorical column gave `n`
  0 and `share` 0 in every cluster, however many of the cluster’s rows
  were missing, so a cluster’s shares added up to less than 1. It now
  counts them. `share_all` was right and is unchanged.

Mended in the data’s id:

- [`ilm_data_id()`](https://huttoncp.github.io/illumex/reference/ilm_data_id.md)
  gave `NA` for a data frame holding `-0` or any of many ordinary
  numbers – 2097153, 4194306, `1 + 2^-21` among them – since one bit
  pattern was read as missing. Two different data frames of one shape
  then had the same id, and
  [`ilm_apply_remedy()`](https://huttoncp.github.io/illumex/reference/ilm_apply_remedy.md)
  applied a remedies table listed for one of them to the other. The id
  is now defined for every number; every id that was defined before is
  unchanged. `-0` is read as `0`, so a data frame holding one has the id
  of the same data frame holding the other.

Mended in
[`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
and
[`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md):

- A numeric column, or a group of one, with no non-missing values (all
  `NA`, all `NaN`, or no rows) stopped them with “arguments imply
  differing number of rows”. Such a group is now described: its `n` is
  0, its `sum` is 0, and every other statistic is `NA`.
- `n` counted infinite values, which every statistic leaves out, so the
  standard error divided by more values than it used. `n` now counts the
  finite values, and the standardised difference (`smd`), which an
  infinite value made `NA`, uses them too.
- A column or group whose only values are infinite stopped them as an
  empty one did. It now has `n` 0, `NA` for its statistics, and as its
  `sum` what [`sum()`](https://rdrr.io/r/base/sum.html) gives for them:
  `Inf`, `-Inf`, or `NaN` for a mix.

New:

- `empty` sets the `sum` of a column or group with no non-missing
  values: 0 by default, or `NA`, or another number that marks such
  groups.
- When a call meets infinite values, an `n_inf` column counts them, and
  one message says where they are and that
  [`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md)
  can set them to `NA`.
- `notes = FALSE` in
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  and
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)
  leaves out the columns of sentences (`gauss_note`, and each table’s
  `note`); every other column is the same.
- `fast = TRUE` in
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  and
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)
  leaves out the costly parts of a description. It means
  `gauss = "none"` and `dispersion = FALSE`, unless either is given, and
  a date-time’s spacing is not worked out: its `spacing`, `regular` and
  `n_gaps` are `NA`, and its note says nothing about spacing. A text
  column’s case variants are not counted: the categorical table has no
  `case_variants` column, and its note says nothing about them. In
  `counts_tb`, values with the same count come in code-point order
  (capitals before small letters), the same on every machine, not in the
  dictionary order of the language settings. Everything else is as the
  default. On 400,000 rows and 20 columns it took 77% to 85% less time
  than the default, and 40% to 49% less than the two switches alone
  (`dev/describe_speed/results/time46_400k_v2_summary.txt`); on one text
  column of a million distinct values, 96% less than the default
  (`dev/describe_speed/results/time46_text_1m_summary.txt`).

Faster, with the same results:

- With `by`,
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md),
  and
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  given several columns, work out the groups once for the call instead
  of once for every column. On 400,000 rows and 20 columns, by one
  variable it took 22% less memory and slightly less time, and by two
  variables 80% less time and 58% less memory (`dev/describe_speed/`).
- With `gauss = "none"` and `dispersion = FALSE`, nothing reads a
  numeric column’s scale, so it is no longer worked out: 34% to 41% less
  time on the same data.
- [`ilm_describe_na_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_na_all.md)
  counts every column’s missing values in one pass, with the groups
  worked out once, instead of one column at a time. On the same data it
  took 91% to 92% less time and 75% to 87% less memory with `by`.
- [`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md)
  and
  [`ilm_recode_errors_vec()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors_vec.md)
  find the values to recode faster: a factor’s on its levels, each level
  once, and a column with no class by a faster match, without first
  copying the rows of a column whose rows are all chosen. A column with
  a class, such as a date, is recoded as before. (Draft wording, for
  Craig; timings to follow.)

## illumex 0.0.8.9007

The two changes below were decided and built in September 2026, and the
GLRM studies in `dev/studies` describe them as the default, but they
never reached this repository’s code. They’re here now. Coordinates,
loadings, fitted values and the penalty chosen by
[`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md),
and so by `ilm_reduce(method = "glrm")`, change.

- [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)
  divides each column’s loss by its loss at the best constant (Udell et
  al. 2016), so every column counts about equally whatever its type.
  Unscaled, a factor with many levels outweighed the numbers, and a
  factor of pure noise could take a dimension of its own (a squared
  loading of 0.82 on two-latent data). Measured over 50 replicates
  (`dev/studies/glrm_scaling.R`): the noise factors’ share of the
  dimensions fell 2 to 7 times, and where every factor was noise,
  recovery of the structure, cluster recovery and imputation all
  improved. With an informative factor of six levels, clusters on the
  other latent were recovered far better (adjusted Rand 0.36 to 0.69)
  while that factor’s own reconstruction and imputation came out a
  little worse.
- [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)
  chooses its penalty from 0.1 to 100, where it stopped at 10. The
  observed cells are split into ten folds and three are held out in
  turn. The grid is walked down from 100, each fold’s fit starting from
  its fit at the value before, and starting again cold when that fit has
  collapsed. Against the old choice, over 50 replicates
  (`dev/studies/glrm_penalty.R`, added here), the error at the missing
  cells fell by up to 9.8% (0.415 to 0.374 on mixed data of 1,000 rows)
  and was no worse anywhere, in 0.26 to 0.95 of the time. Where the data
  hold little shared structure, the penalty chosen can now be larger
  than 10, and the fit shrinks further toward the column means. The
  numbers in
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)’s
  help for `lambda`, and the timings in
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)’s,
  are measured on this code.

## illumex 0.0.8.9006

- `ilm_sim()`, the example data, is renamed
  [`ilm_example_data()`](https://huttoncp.github.io/illumex/reference/ilm_example_data.md),
  and its alias `iml_sim()` is now
  [`iml_example_data()`](https://huttoncp.github.io/illumex/reference/ilm_example_data.md).
  The arguments, the data and the results are unchanged. The old names
  are gone, with no deprecated copy, because illume uses `ilm_sim()` for
  its own function, which simulates whole datasets from a model. Code
  that called `ilm_sim()` for illumex’s example data needs the new name.

## illumex 0.0.8.9005

- A category’s v-test in
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)
  no longer has the wrong sign. When a count was on one side of its
  expectation but not beyond the middle of its distribution, its tail
  was above one half, and the normal quantile of that tail had the
  opposite sign: a level over-represented in a cluster could get a
  negative v-test, and an under-represented one a positive v-test. Such
  a count now gets 0, as a count exactly at its expectation does. Values
  whose tail is below one half are unchanged.
- The credits now say that only `ilm_vtest_mean()`, the v-test of a
  mean, is adapted from FactoMineR’s `catdes()`. `ilm_vtest_share()`,
  the v-test of a share, was written from its published definition
  (Lebart, Piron and Morineau 2006, section 6.3.2), and the README, its
  code and
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)’s
  help now credit that source. FactoMineR’s authors remain copyright
  holders. No result changes.
- The credits for PCAmixdata now name `ilm_famd_z()`, the internal
  function that builds the matrix `ilm_famd()` reduces, alongside
  `ilm_famd()`: it is part of the code validated against, and possibly
  adapted from, PCAmixdata’s `PCAmix()`. No result changes.
- [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)’s
  help no longer attributes its threshold for an ambiguous row to
  Kaufman and Rousseeuw (1990). Their scale (0.25 or below: no
  substantial structure) grades a whole clustering by its silhouette
  coefficient, not a single row; the default of 0.1 is illumex’s own
  choice. No result changes.
- [`ilm_check_missing()`](https://huttoncp.github.io/illumex/reference/ilm_check_missing.md)
  was rewritten from the published conditions it rests on (White and
  Carlin 2010; Hughes et al. 2019; Little and Rubin 2019), with the
  sources cited in its help. The help now says which parts are published
  and which are illumex’s own: the association screen’s form and
  thresholds, the outcome test and its effect measure, and the verdicts.
  What changes:
  - A new argument, `unit`, names the column that identifies the unit
    when the data have several rows per unit (visits of a subject,
    members of a household). The tests assumed independent rows, and
    their p-values were too small on such data.
    - A test whose missingness and variables are constant within each
      unit runs on one row per unit.
    - Any other test uses a cluster-robust (sandwich) variance (Liang
      and Zeger 1986). With fewer than 30 units, the sandwich test gives
      no p-value.
      - The floor of 30 units comes from a simulation of the test’s
        size: below 30 units, or when units have different numbers of
        rows, it rejected too often.
    - The result gains `unit`, `n_units` and, in `associations` and
      `outcome_test`, a `method` column saying which way each test ran.
  - Without `unit`, data that look like several rows per unit (a numeric
    column taking one value per level of a categorical one) now give a
    warning that the p-values assume independent rows.
  - For a two-level categorical column, the screen’s chi-squared test
    and Cramér’s V no longer apply a continuity correction: Cramér’s V
    is defined from Pearson’s uncorrected statistic (Agresti 2013,
    pp. 75 and 110). Their values change slightly; other columns’ do
    not.
  - The verdict messages claim no more than the sources support:
    - `"RELATED_TO_OUTCOME"` now says complete-case estimates MAY be
      biased, not that they are. It names the case where they are not: a
      covariate missing because of its own value, where complete cases
      are unbiased and imputation assuming MAR is the biased choice. It
      advises running both analyses and explaining any difference (White
      and Carlin 2010, p. 2928).
    - `"MCAR_NOT_REJECTED"` and `"RELATED_TO_COVARIATES"` now say “no
      evidence of”, not “no relation”, and report how many values are
      missing. Such checks have little power when few values are
      missing.
  - For a categorical outcome with more than two levels, the outcome
    test’s effect is now a multiple partial correlation that does not
    depend on the order of the levels. For a numeric or two-level
    outcome it is unchanged.
  - Dates now enter the outcome test as elapsed time, whatever their
    number of distinct values. A date with more than 20 values was left
    out before. The screen still treats a date as categorical.
  - A result with nothing missing now has every field, `outcome_test`
    (`NULL`) and `min_effect` included.
  - `min_effect`, `alpha`, `adjust` and `verbose` are checked, with an
    error naming what they must be.
- A category’s test-value in
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)
  now follows its published definition (Lebart, Piron and Morineau
  2006): the probability of a count at least as large as the cluster’s,
  under random allocation, as a standard normal quantile. The sources
  define it for an over-represented value; an under-represented one
  takes the mirrored lower tail, and a count exactly at its expectation
  0, as illumex’s own extension. It used a mid-p probability, which
  counts only half of the observed count’s own probability; the
  published definition counts all of it, and reproduces the worked
  example of Husson, Lê and Pagès (2017, p. 157) exactly (6.64).
  Test-values for categories are therefore smaller in size than before,
  most on thin levels (by 0.51 on a level of 3 rows in 900), and a count
  exactly at its expectation now gets
  0.  On the package’s examples every profile sentence is unchanged. The
      function was rewritten from the published definition.
- [`ilm_frame_issues()`](https://huttoncp.github.io/illumex/reference/ilm_frame_issues.md)
  and
  [`ilm_check_frame()`](https://huttoncp.github.io/illumex/reference/ilm_check_frame.md)
  no longer call a unit-level covariate rank deficient. In repeated
  measures a subject’s age, repeated over the subject’s visits, is a
  combination of the subject’s levels by construction; it was reported
  as `rank_deficient`, a FAIL in
  [`ilm_check_frame()`](https://huttoncp.github.io/illumex/reference/ilm_check_frame.md)
  with a remedy to drop it, though with the subject as a grouping it is
  estimable and wanted. A number built from one categorical column alone
  is now reported as `unit_level` (“age per subject”), OK in the check,
  with words saying it is confounded with the grouping only if that
  enters a model as fixed effects. A combination of several columns is
  still `rank_deficient`.
- [`ilm_remedy_tiers()`](https://huttoncp.github.io/illumex/reference/ilm_remedy_tiers.md)
  gives the ordered tiers a target’s remedies are ranked by:
  `representation`, `values` and `rows` for a data frame, and
  `numerical`, `structural` and `estimand` for a fitted model unless its
  class has a method of its own, as a Bayesian fit’s may, with a `prior`
  tier. A package building a remedies table asks it rather than assuming
  a set, and [`c()`](https://rdrr.io/r/base/c.html) refuses to combine
  tables ranked by different sets, which would rank one table’s remedies
  by the other’s order.

## illumex 0.0.8.9004

- Clusters are numbered by size, largest first; between two of one size,
  the one whose first row comes first in the data is numbered first.
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)
  numbered them as k-means left them, so the same partition could be
  “Cluster 1” in one run and “Cluster 3” in the next. The numbers now
  depend only on the partition: cluster 1 is the largest, small clusters
  come last, and a cluster keeps its colour in the plots. The cluster
  tables, a profile’s paragraphs and the `_na` versions follow the same
  numbers; the figures are unchanged.
- `ilm_plot_anomaly(type = "row")` draws on a narrow device. On one 3
  inches wide or less – a small plot pane, or a vignette’s default
  figure – it stopped with “invalid graphics state”, since its legend
  left the bars no room. The legend is now dropped when the plot would
  have less than an inch beside it, with a message saying which colour
  is which, and in this view and `"drivers"` long column names are
  shortened to fit, where they stopped with “figure margins too large”.
- When the data, not `k_max`, set the most clusters there can be – as
  many as distinct points, such as four patterns of missing values –
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)
  says so in a message (“k = 4 is the most these data allow: they have 4
  distinct patterns of missing values … Raising `k_max` would change
  nothing”). It used to warn that the search had run out of room and to
  raise `k_max`, which changed nothing. The warning stays for a `k` at
  `k_max` when `k_max` was the limit.
- The help for `ndim` in
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)
  and
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)
  says how to choose it: on mixed data with few columns, dimensions past
  the first few can carry one categorical column’s levels, and
  clustering then splits the groups along them. A study measured
  choosing `ndim` by parallel analysis instead
  (`dev/studies/ndim_choice.R`): it recovered the groups where five
  dimensions split them, but did worse on numeric data with
  well-separated clusters, so the default stays five.
- The help is corrected and made consistent:
  - [`ilm_outliers_all()`](https://huttoncp.github.io/illumex/reference/ilm_outliers_all.md)
    documents its own `method` (`"iqr"`, `"mad"` or `"zscore"`), `na.rm`
    and `by`, where it showed
    [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)’s;
  - the results of
    [`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md),
    [`ilm_boot_diff()`](https://huttoncp.github.io/illumex/reference/ilm_boot_diff.md),
    [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md),
    [`ilm_check_missing()`](https://huttoncp.github.io/illumex/reference/ilm_check_missing.md)
    and
    [`ilm_counts_tb_all()`](https://huttoncp.github.io/illumex/reference/ilm_counts_tb_all.md)
    name every column and element they hold;
  - pages with no `by` no longer say it is never negated, and the
    progress bar’s page no longer describes several cores;
  - the plot pages say what each plot draws;
  - studies the help cites are linked on GitHub;
  - the examples that cluster run only when the cluster package is
    installed, and the examples that draw random numbers set a seed;
  - British spelling throughout, as DESCRIPTION declares (“generalised”,
    “studentised”), “Gaussian” in prose, “dataset”, and authors’ names
    as they write them (Cramér, Pagès).
- The profiling and anomaly-detection vignettes now run their code, on
  simulated data shown on the page, where before their output was typed
  by hand.
- Prints lose their trailing spaces; `ilm_reduce(method = "glrm")`’s
  header is split to stay under 80 characters, and a profile’s warning
  about a re-labelling clustering is wrapped as its paragraphs are.
- [`ilm_copies()`](https://huttoncp.github.io/illumex/reference/ilm_copies.md)
  and
  [`ilm_dupes()`](https://huttoncp.github.io/illumex/reference/ilm_dupes.md)
  sort by text columns far faster, and
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  counts a text column’s empty strings without trimming every value; the
  results are identical. On a million rows,
  [`ilm_dupes()`](https://huttoncp.github.io/illumex/reference/ilm_dupes.md)
  keyed on two text columns took 0.45 s, where it took 11.3 s, and
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)
  on three text columns 0.47 s, where it took 1.56 s. Copies of a value
  that is not valid UTF-8 now sort together; they could be parted
  before.
- A cleaning loop: checks that find messy data, remedies written out as
  code, and a record of what was done and why.
  [`ilm_check_data()`](https://huttoncp.github.io/illumex/reference/ilm_check_data.md)
  runs the checks and says what each found;
  [`ilm_remedies()`](https://huttoncp.github.io/illumex/reference/ilm_remedies.md)
  lists the remedies, each with a key that names the change
  (`drop_cols/same`) and stays the same from one version to the next;
  [`ilm_apply_remedy()`](https://huttoncp.github.io/illumex/reference/ilm_apply_remedy.md)
  makes one, runs its check again, and logs it with the reason given;
  and
  [`ilm_cleaning_script()`](https://huttoncp.github.io/illumex/reference/ilm_cleaning_script.md)
  writes the log as an R script that replays the cleaning on the raw
  data. Nothing changes until a remedy is applied. The first check is
  [`ilm_check_frame()`](https://huttoncp.github.io/illumex/reference/ilm_check_frame.md),
  the whole-frame problems
  [`ilm_frame_issues()`](https://huttoncp.github.io/illumex/reference/ilm_frame_issues.md)
  finds, with
  [`ilm_drop_cols()`](https://huttoncp.github.io/illumex/reference/ilm_drop_cols.md)
  as their remedy; the others follow. A remedy table belongs to the data
  it was listed for, identified by
  [`ilm_data_id()`](https://huttoncp.github.io/illumex/reference/ilm_data_id.md),
  which changes with any value or any reordering of rows or columns, and
  a remedy listed for other data is refused. A secret a remedy needs is
  given as `ilm_secret("VAR")` and is never written into the table, the
  log or the script.
- [`ilm_remedies()`](https://huttoncp.github.io/illumex/reference/ilm_remedies.md),
  [`ilm_apply_remedy()`](https://huttoncp.github.io/illumex/reference/ilm_apply_remedy.md)
  and
  [`ilm_remedy_table()`](https://huttoncp.github.io/illumex/reference/ilm_remedy_table.md)
  are now generics in illumex, with tables built by
  [`ilm_remedy_assemble()`](https://huttoncp.github.io/illumex/reference/ilm_remedy_assemble.md),
  so illume’s model remedies and illumex’s data remedies are one system.

## illumex 0.0.8.9003

- illumex is now licensed under the GNU General Public License, version
  2 or later (GPL (\>= 2)).
- Versions of illumex before 18 October 2026 (commit 31b6b1a) were
  labelled with the MIT licence. That label was wrong for part of the
  code: those versions included code adapted from FactoMineR, and
  possibly from PCAmixdata, both licensed under the GPL (\>= 2). Code
  adapted from GPL-licensed packages can’t be offered under the MIT
  licence, and those versions also didn’t credit the authors of those
  packages. The adapted code was never available under MIT and remains
  under its original licences. From 18 October 2026, illumex is licensed
  under the GPL (\>= 2), and DESCRIPTION credits the authors of
  FactoMineR and PCAmixdata.
- [`ilm_frame_issues()`](https://huttoncp.github.io/illumex/reference/ilm_frame_issues.md)
  now spells Cramér’s V with its accent in the `detail` of a
  `redundant_categories` row (“Cramér’s V = …; each largely predicts the
  other”), so code that matches the old “Cramer’s V” text needs
  updating. The help, comments and this file spell Cramér’s name
  throughout.
- [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)’s
  help and the validation article credit the factor analysis of mixed
  data to Escofier (1979), who proposed it, and to Pagès (2004), who
  named it, and cite Escofier (1979). They had credited the mixed method
  to Chavent et al., or FAMD to Pagès alone.
- illumex needs tinyplot 0.7.0 or later, as
  [`ilm_plot_var_pairs()`](https://huttoncp.github.io/illumex/reference/ilm_plot_var_pairs.md)
  does: it draws with
  [`tinyplot::tinypairs()`](https://grantmcdermott.com/tinyplot/man/tinyplot.data.frame.html),
  which 0.7.0 brought. It used to ask for 0.6.1 and stop on a pairs plot
  there.
  [`ilm_plot()`](https://huttoncp.github.io/illumex/reference/ilm_plot.md)’s
  `theme` is now always checked against
  [`tinyplot::tinytheme_list()`](https://grantmcdermott.com/tinyplot/man/tinytheme_register.html).
- A test that calls
  [`stats::alias()`](https://rdrr.io/r/stats/alias.html), which loads
  MASS, skips when MASS is not installed, so the tests pass with no
  suggested package installed.
- A cluster that
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)
  marks small opens its paragraph in a profile by saying it is too small
  to describe reliably: “Cluster 3 is too small to describe reliably: 2
  rows, 1.3% of the data (stable).” Its figures are all still given; the
  closing sentence keeps that it could be a real minority pattern or a
  data problem.
- [`ilm_boot_diff()`](https://huttoncp.github.io/illumex/reference/ilm_boot_diff.md)’s
  `p_superiority` and
  [`ilm_outliers()`](https://huttoncp.github.io/illumex/reference/ilm_outliers.md)’s
  `score` (and
  [`ilm_outliers_all()`](https://huttoncp.github.io/illumex/reference/ilm_outliers_all.md)’s)
  are no longer rounded in the result: they keep their full value, and
  their prints round them, to 4 and 3 decimals, by the shared rule. What
  prints is unchanged.
- At k = 1,
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)
  prints “No distinct clusters”: the one-row table and its stability,
  which said nothing, give way to what the rows are – a continuum, when
  the gap statistic finds no grouping better than one group, to describe
  with
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)
  or follow with
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md).
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)
  then has no cluster to describe, and says no more.
- [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md)
  keeps its default scoring and checks its own residuals: when their
  tails are heavier than all but 2 of 40 reference datasets’ (p \<=
  0.05), it warns that on such data the scan flags rows that are not
  anomalous. The scores, p-values and flags are unchanged; the check’s p
  is kept as `attr(x, "tail_p")`. The help gains a section on when the
  scan over-flags – heavy tails, clustered rows, few columns – and says
  the warning covers heavy tails but not clustering.
- A floor or a ceiling is named first in `gauss_note`, whatever the
  index, on every numeric variable with at least 5 distinct values, or 4
  on a short scale: when the count at the bound is at least 5 and 2% of
  the values, at least twice the next value’s count, and significantly
  above it (one-sided exact test at 0.001). The rule is the one the
  floor-rule studies confirmed, at the stricter ratio of 2
  (`dev/studies/floor_rule3.R`). It was checked only on continuous
  variables with more than 20 distinct values before. A short scale is
  whole numbers spanning at most 10 points, read as below, or an ordered
  factor; a 3-point scale or a 0/1 variable is not read. The advice
  follows the variable’s kind:
  - a continuous floor or ceiling: “12% of values sit exactly at the
    minimum (0.5): a floor, see ilm_censor()”, as before;
  - a count’s excess zeros: “68% are 0, far above the next value: excess
    zeros, see a two-part or zero-inflated model”;
  - a rating scale’s floor or ceiling – whole numbers from 1 spanning at
    most 10 points, or symmetric about 0 (-3 to 3), or an ordered
    factor’s levels: “30% of values sit at the scale’s lowest point
    (-3): it cannot separate people there, see an ordinal model”, and
    the same at the highest point. An ordinal model uses only the order,
    so a scale centred on 0 needs no shifting first;
  - whole numbers from 0 to at most 10, which may be a count or a rating
    (a 0-3 PHQ-9 item, a 0-3 count of visits), name both: “68% are 0,
    far above the next value: excess zeros if a count (see a two-part or
    zero-inflated model); if a rating, it can’t separate people there
    (see an ordinal model)”, and at the top, “20% are 3, far above the
    next value: a cap if a count (see ilm_censor()); if a rating, it
    can’t separate people there (see an ordinal model)”. An ordered
    factor’s bounds are its declared first and last levels: a pile at
    the lowest level used, when the first is unused, is not called the
    scale’s lowest point. With `by`, each group is read against its
    variable’s scale, so a count is not read as a rating in a group
    whose values happen to run from 1, and a rating’s floor is its
    lowest point, not a group’s lowest value. A variable’s name is not
    read: one named for a measurement is classed by its values like any
    other.
- [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)’s
  `dispersion` is left blank for a variable read as a rating – whole
  numbers from 1 spanning at most 10 points – as it was already for one
  centred on 0: a variance-to-mean ratio means nothing there. Counts
  keep it, and so do whole numbers from 0 to at most 10, which may be
  counts.
- A description prints the same numbers on every computer.
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md),
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md),
  [`ilm_describe_na()`](https://huttoncp.github.io/illumex/reference/ilm_describe_na.md)
  and the clusters’ table in
  [`ilm_describe_clusters()`](https://huttoncp.github.io/illumex/reference/ilm_describe_clusters.md)
  round by the shared display rules, half away from zero after clearing
  floating-point noise, and write each column as text in the layout R’s
  print gives it. R’s own print could show a value on a rounding
  boundary differently on an Intel machine and on Apple silicon (a
  median of 34420.195 as 34420.2 or 34420.19); every value is now
  rounded once, from the value kept, so 40410.4647 shown to two decimals
  is 40410.46. Away from a boundary every print is as it was. The same
  rule covers every other print: the tables of
  [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md),
  [`ilm_var_contrib()`](https://huttoncp.github.io/illumex/reference/ilm_var_contrib.md),
  [`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md),
  [`ilm_boot_diff()`](https://huttoncp.github.io/illumex/reference/ilm_boot_diff.md),
  [`ilm_outliers()`](https://huttoncp.github.io/illumex/reference/ilm_outliers.md)
  and
  [`ilm_outliers_all()`](https://huttoncp.github.io/illumex/reference/ilm_outliers_all.md),
  the gaussian check, and the numbers in the lines of
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md),
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md),
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md),
  [`ilm_check_missing()`](https://huttoncp.github.io/illumex/reference/ilm_check_missing.md),
  the notes and frame checks, and the plots’ titles and labels, where
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html) rounded an exact
  tie by the C library’s rule (a cluster of 49 rows in 400 is 12.3%, not
  12.2%).
- A description by two variables compares, with `smd`, the second’s
  groups within each level of the first – exposure within a modifier,
  controls split by exposure – and names a level of the second as the
  reference: exposed against unexposed controls, never cases against
  controls. Only `smd` changes; every other print is as before.
- Choosing rows. Every function that acts on a data frame takes
  `subset`, applied first, before `cols`, `by` and everything else: a
  logical vector (`NA` left out), row positions, named patterns
  (`subset = c(site = "^north")`), or
  [`ilm_sample()`](https://huttoncp.github.io/illumex/reference/ilm_sample.md).
  `subset_negate = TRUE` takes the other rows – a holdout – and
  `subset_fixed = TRUE` matches the patterns literally. Results name
  rows by the data’s own row numbers, so they join back as they are. A
  subset of an
  [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md)
  result is an error: subset the data before
  [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md).
  See
  [`?ilm_selection`](https://huttoncp.github.io/illumex/reference/ilm_selection.md).
- [`ilm_describe_clusters()`](https://huttoncp.github.io/illumex/reference/ilm_describe_clusters.md),
  new, for data whose rows sit in clusters – patients within sites,
  visits within people. It counts the clusters and the rows in each, and
  describes each variable that is the same on every row of a cluster
  once per cluster, where described over the rows a large cluster would
  count many times over. The variables that vary within clusters are
  named, for
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md).
  It takes `cols` and `subset` as every function does.
- A model is a fifth form of `subset`, for the rows it analysed:
  `ilm_describe_all(d, subset = fit)` describes the rows a fit from
  illume’s `ilm_model()` used, without the ones it dropped, and an
  `ilm_dag_model()` the rows every adjustment set used.
  `subset_negate = TRUE` gives the rows the model dropped, to check
  whether they differ. The result prints
  `297 of 300 rows (analysed by the model)` and keeps copies of what
  identifies each fit, to check against it with
  [`identical()`](https://rdrr.io/r/base/identical.html). `data` must be
  the data the model was fitted to.
- `ilm_sample(n, prop, by, seed, within, min)`, new, draws rows for
  `subset`: `n` of them, or a share `prop`; with `by`, whole groups, so
  a holdout never splits one; with `within`, rows inside every cluster,
  every cluster kept – the remedy for data too large to fit. The draw
  inside clusters is proportional, at least `min` rows from each (all of
  a smaller one), and nested levels
  (`within = c("school", "classroom")`) draw inside the finest; an id
  repeated across a coarser level, or crossed groupings, are refused for
  now. The result keeps the shares kept (the smallest, median and
  largest) and what derives each row’s chance of being kept, which
  [`ilm_subset()`](https://huttoncp.github.io/illumex/reference/ilm_subset.md)
  carries as `attr(, "ilm_inclusion")`. Crossed factors are drawn by
  factor: `by = c(rater = 0.3, item = 0.2)` draws a share (or a count)
  of each factor’s levels on its own and keeps the rows whose levels
  were all drawn; 1 or `"all"` keeps a factor whole. `within` is for
  nested levels only, and points a crossed pair to `by`.
  `report_by = c("rater", "item")` reports what a sample left of those
  columns – levels and rows kept, and whether each pair is still
  connected – on the result, with a warning (counts only) when a level
  is left with fewer than 2 rows or a pair falls apart. A seed draws the
  same rows every time and leaves your random stream as it was.
- [`ilm_subset()`](https://huttoncp.github.io/illumex/reference/ilm_subset.md),
  new, returns the rows and columns a function would use, rows first,
  with the original row numbers as row names.
- `cols_fixed = TRUE` matches a `cols` pattern literally, as a
  substring; a column name still wins.
- A result made from chosen rows or columns says so above what it prints
  – `119 of 600 rows (subset)`, `481 of 600 rows (subset, negated)`,
  `Columns: 5 of 8 (excluded: id, name, date)`, with more than eight
  excluded names cut to “and N more” – and a plot says it in a message
  when rows were left out.
- [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)
  takes `cols` and `subset`: on a data frame it reduces, or on
  coordinates, `cols` chooses the columns before any reduction; on an
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)
  result, whose dimensions `ndim` chose, `cols` is an error.
  [`ilm_cluster_na()`](https://huttoncp.github.io/illumex/reference/ilm_cluster_na.md)
  takes `subset`.
- Pre-release changes to arguments:
  - [`ilm_copies()`](https://huttoncp.github.io/illumex/reference/ilm_copies.md)
    and
    [`ilm_dupes()`](https://huttoncp.github.io/illumex/reference/ilm_dupes.md)
    take their key columns as `cols`, in every form and with
    `cols_negate`, in place of `...`: `ilm_copies(d, "id")` still works;
    `ilm_copies(d, "id", "date")` becomes
    `ilm_copies(d, c("id", "date"))`.
  - [`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md)’s
    `rows` is renamed `subset`, and it takes `subset_negate`,
    `subset_fixed`, `cols` in every form, `cols_negate` and `cols_fixed`
    (a random sample is refused there). `keep_all = TRUE`, the default,
    returns every row and column with the chosen cells recoded;
    `keep_all = FALSE` returns only the chosen rows and columns.
  - [`ilm_check_missing()`](https://huttoncp.github.io/illumex/reference/ilm_check_missing.md)’s
    `covariates` takes every form of `cols`, with `covariates_negate`
    and `covariates_fixed`.
- [`ilm_copies()`](https://huttoncp.github.io/illumex/reference/ilm_copies.md)
  and
  [`ilm_dupes()`](https://huttoncp.github.io/illumex/reference/ilm_dupes.md)
  return rows with the data’s own row numbers (or names) as row names,
  where they were numbered afresh, so the rows found join back onto the
  data.
- `ilm_reduce(method = "glrm")`’s `ind_coord` starts with `row_id`, as
  its help says and as the other routes give it; it had only the
  dimensions.
- [`ilm_wash_df()`](https://huttoncp.github.io/illumex/reference/ilm_wash_df.md)
  takes neither `subset` nor `cols`, and its help says to choose the
  part to wash with
  [`ilm_subset()`](https://huttoncp.github.io/illumex/reference/ilm_subset.md)
  first.
- Every `ilm_plot_*()` that passes `...` to tinyplot now has its own
  `subset`, which takes the place of tinyplot’s.
- [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md),
  [`ilm_describe_na_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_na_all.md),
  [`ilm_counts_all()`](https://huttoncp.github.io/illumex/reference/ilm_counts_all.md),
  [`ilm_counts_tb_all()`](https://huttoncp.github.io/illumex/reference/ilm_counts_tb_all.md),
  [`ilm_plot_all()`](https://huttoncp.github.io/illumex/reference/ilm_plot_all.md)
  and
  [`ilm_plot_na_all()`](https://huttoncp.github.io/illumex/reference/ilm_plot_na_all.md)
  take `cols` and `cols_negate`, as
  [`ilm_outliers_all()`](https://huttoncp.github.io/illumex/reference/ilm_outliers_all.md)
  does. Where `class` already narrows the columns, `cols` chooses among
  those. `cols` comes right after `by` (after `data` in
  [`ilm_counts_tb_all()`](https://huttoncp.github.io/illumex/reference/ilm_counts_tb_all.md),
  which has no `by`), so a call that passed the next argument by
  position now needs its name: `ilm_describe_all(d, "grp", 2)` becomes
  `ilm_describe_all(d, "grp", digits = 2)`.
- Every function that takes `cols` takes `cols_negate`: with
  `cols_negate = TRUE`, `cols` names the columns to leave out –
  `cols = c("id", "site")`, `cols = "^score_"` or `cols = is.numeric` –
  and every other column the function can use is used. `by` is never
  negated. See
  [`?ilm_selection`](https://huttoncp.github.io/illumex/reference/ilm_selection.md).
- A `by` argument takes column names, as the help now says; only
  [`ilm_outliers_all()`](https://huttoncp.github.io/illumex/reference/ilm_outliers_all.md)’s
  also takes a pattern or a predicate. A pattern or a function given as
  `by` elsewhere is one clear error (“`by` takes column names; ^grp is
  not one”) rather than a message from deep inside the call.
- [`ilm_reduce_na()`](https://huttoncp.github.io/illumex/reference/ilm_reduce_na.md),
  [`ilm_profile_na()`](https://huttoncp.github.io/illumex/reference/ilm_profile_na.md),
  [`ilm_plot_var_all()`](https://huttoncp.github.io/illumex/reference/ilm_plot_var_all.md)
  and
  [`ilm_plot_var_pairs()`](https://huttoncp.github.io/illumex/reference/ilm_plot_var_pairs.md)
  take a pattern or a predicate as `cols`, as the help always said; they
  took names only.
- Numbers are written in full with at most 15 figures before the point
  and, below 1, at most 6 decimals, after rounding, and in R’s
  scientific notation beyond, so sentences and reports match R’s printed
  tables: “1.23e+300”, “1.00e-05”, “5.05e-08”, with the exponent’s sign
  and at least two digits. To 3 figures, 0.0001 is “0.000100” and
  0.00001 is “1.00e-05”; the decimals are counted with the zeros at the
  end kept, so dropping them does not move the switch. A value shown to
  significant figures keeps them in the mantissa (“1.00e+15”). One shown
  to fixed decimals keeps its declared decimals however small (0.0000001
  to 8 decimals is “0.00000010”), and goes scientific only from 1e15, at
  7 figures, as R prints it (“1.234568e+20”). p-values, clock times and
  ordinals are unchanged.
- A value just below a power of ten whose 15 figures are all nines keeps
  them: 999,999,999,999,999 was shown as 1,000,000,000,000,000 when
  asked for 15 figures, because
  [`log10()`](https://rdrr.io/r/base/Log.html) of it is 15.
- The shared display rules take a group of numbers read together – an
  estimate with its interval, a list of predicted values – and write
  every value at the group’s decimals: none when every value is whole;
  otherwise enough for 3 figures at the group’s median size, and for its
  smallest value to show a figure, at most 6. A value that needs more
  than 6 decimals to show a figure, or is 1e15 or more, is written in
  scientific notation at 3 figures and sets nothing, so it does not drag
  the others to 6 decimals: 1.25, 0.00000004 and 3.5 read “1.25”,
  “4.00e-08” and “3.50”. So 12.3456, 0.5 and 250.75 read “12.3”, “0.5”
  and “250.8”, and -0.034, 0.0125 and -0.5 read “-0.0340”, “0.0125” and
  “-0.5000”.
- The development version moves to 0.0.8.9003, so that a package needing
  the scientific notation and the group decimals of the shared display
  rules can require them.

## illumex 0.0.8.9002

- The display rules every printed number follows live in
  `R/shared-helpers.R`, the same byte for byte in illume, with the
  helpers the packages already shared (`ilm_wrap()`, `ilm_and()`, the
  progress bar, the random-stream restore and the plotting-symbol
  names), so they cannot drift apart. Their hand-written cases are in
  `tests/testthat/fixtures/format_cases.csv`. Numbers round half away
  from zero, after clearing floating-point noise, where R’s own rounding
  took a tie to even: a profile’s paragraph showed 109 of 400 rows as
  27.2%, now 27.3%. A duration’s quartiles are printed by the same rule
  as a number’s (“1,230 days”, not “1230 days”).
- Numbers shown at three significant figures keep their trailing zeros
  (10.0, 2.50, 51.0), and an estimate that happens to be whole still
  shows its figures: 42 is “42.0” and 19234 “19,200”. A count, or a data
  value that is a whole number (a profile’s quartile of whole-number
  data), is shown whole. The prints the tests hold are unchanged;
  profile sentences quoting a quartile that is not whole show its
  figures (“2.50”).
- [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  describes values too large for a finite spread (near 1e300) without
  assessing their shape, and says so in the note: “values too large to
  assess”.
- The development version moves to 0.0.8.9002, so that a package needing
  the shared display rules can require them: illume, whose copy of
  `R/shared-helpers.R` is tested against the installed illumex, then
  fails clearly against an older illumex instead of finding none of the
  file’s names.

## illumex 0.0.8.9001

- Text that is not valid UTF-8 – a file saved in Windows-1252 or Latin-1
  and read as UTF-8 – no longer stops illumex. One such value among 1.4
  million rows stopped
  [`ilm_wash_df()`](https://huttoncp.github.io/illumex/reference/ilm_wash_df.md)
  (“input string 1328351 is invalid UTF-8”, from
  [`trimws()`](https://rdrr.io/r/base/trimws.html)). Such text is now
  left as it is, its bytes unchanged and no encoding guessed:

  - [`ilm_wash_df()`](https://huttoncp.github.io/illumex/reference/ilm_wash_df.md)
    completes, and warns which columns hold such text, how many values
    and their first rows, and how to read the file in its own encoding
    or convert it with [`iconv()`](https://rdrr.io/r/base/iconv.html);
    the result keeps the same table as `attr(x, "not_utf8")`. A column
    name that is not valid UTF-8 is cleaned with its stray byte spelled
    out (`caf_e9`).
  - `ilm_wash_df(encoding = )` converts such text, given the file’s
    encoding: `encoding = "windows-1252"` converts the values, factor
    levels and column names that are not valid UTF-8 from it, and a
    message says how many values were converted in each column (also
    `attr(x, "converted")`). Valid text is never touched and no encoding
    is guessed. A value that does not convert, or does not convert back
    to the same bytes, is left as it is and reported. Without the
    argument, the warning suggests it by name.
  - [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
    and
    [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)
    describe such a column, and its note says how many values are not
    valid UTF-8.
  - Plots draw such text with its stray bytes spelled out (`caf<e9>`):
    R’s graphics devices cannot draw it, and the pdf device crashed R.
    Prints that list column names show them the same way.
  - [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md),
    [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)
    and `ilm_anomaly(method = "iforest")` stop, naming the columns, when
    a column’s name is not valid UTF-8, since no model can be built from
    it.

- [`ilm_plot_var_pairs()`](https://huttoncp.github.io/illumex/reference/ilm_plot_var_pairs.md)
  without `by` draws again. It failed on every such call with “formal
  argument by matched by multiple actual arguments”:
  [`tinyplot::tinypairs()`](https://grantmcdermott.com/tinyplot/man/tinyplot.data.frame.html)
  keeps an explicit `by = NULL` from its call and adds its own, so `by`
  is now passed only when there is one.

- `ilm_reduce(method = "glrm")` keeps only the dimensions that carry
  variation: a singular value of the centred low-rank product at or
  below `sqrt(.Machine$double.eps)` times the first, the numerical-rank
  cut [`MASS::ginv()`](https://rdrr.io/pkg/MASS/man/ginv.html) uses, is
  zero to rounding. Heavy shrinkage can leave fewer such dimensions than
  were fitted, and a zero singular value’s direction is arbitrary, so
  its loadings differed from one platform to the next (0.964 on one,
  0.930 on another, for the same fit). The print says so (“4 dimensions
  carry variation (5 fitted; after shrinkage the 5th has none)”), the
  coordinates and loadings cover the dimensions kept, and
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)
  reports its own (`rank_kept`).

- [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md),
  and so
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md),
  lets each k-means start run to 100 iterations, where
  [`stats::kmeans()`](https://rdrr.io/r/stats/kmeans.html) stops at 10.
  On the gap statistic’s reference sets the old limit stopped some
  starts early and warned once for each – 128 warnings on one census
  study – though the chosen number of clusters was the same
  (`dev/studies/kmeans_iter.R`). A start that still stops at the limit
  is now counted, and the printed result says so once.

- The note on incomplete rows (from
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)
  and
  [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md))
  no longer rounds a share to a limit it has not reached: 99.8% of rows
  complete printed as “only 100%”, and a column 0.2% missing as “0%”.

- The help of
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md),
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md),
  [`ilm_profile_na()`](https://huttoncp.github.io/illumex/reference/ilm_profile_na.md),
  [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md)
  and
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)
  says how large a data set each handles, measured on one core of a 16
  GB Windows machine at 10,000 to 250,000 rows
  (`dev/studies/scale_check.R`, results beside it):

  | function | 10,000 rows | 50,000 | 100,000 | 250,000 |
  |----|----|----|----|----|
  | describe, frame checks, counts, outliers, missing-data check, cleaning, plots | under 1 s | under 4 s | under 6 s | under 16 s |
  | [`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md) (2,000 resamples) | 2 s | 14 s | 24 s | 53 s |
  | [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md), the default | under 1 s | under 1 s | under 1 s | under 1 s |
  | [`ilm_var_contrib()`](https://huttoncp.github.io/illumex/reference/ilm_var_contrib.md) | 5 s | 17 s | 33 s | 83 s |
  | [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md) | 32 s | 13 min | over 15 min | – |
  | `ilm_anomaly(method = "iforest")` | 3.5 min | over 15 min | – | – |
  | `ilm_reduce(method = "glrm")` | 5 min | over 15 min | – | – |
  | [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md) with `k` given | 35 s, 1.2 GB | fails: 9.3 GB | – | – |
  | [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md), `k` chosen (the default); [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md), [`ilm_profile_na()`](https://huttoncp.github.io/illumex/reference/ilm_profile_na.md) | over 15 min | – | – | – |

  Every clustering computes silhouettes from a full distance matrix,
  which is what stops it at about 40,000 rows on 16 GB.

- The development version moves to 0.0.8.9001, so that a package needing
  this cycle’s changes can require them. Builds made before these
  changes also called themselves 0.0.8.9000, among them ones whose
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)
  still needs PCAmixdata.

- [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)’s
  `skew` and `kurt` are now the type 2 estimators of Joanes and Gill
  (1998), the ones SAS and SPSS report, where they were type 3 (e1071’s
  default). Type 2 kurtosis is unbiased for normal data; type 3 averages
  -0.54 at n = 20 and -0.24 at n = 50. The same kurtosis decides
  `gauss_note`’s “heavy-tailed” and “light-tailed”, so a small sample is
  called light-tailed less often: in the recorded prints, one group of
  20 (excess kurtosis -1.045 before, -0.715 now) no longer is.

- The help for
  [`ilm_copies()`](https://huttoncp.github.io/illumex/reference/ilm_copies.md),
  [`ilm_counts()`](https://huttoncp.github.io/illumex/reference/ilm_counts.md),
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  and
  [`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md)
  says when each is worth running and what to read in it: copies before
  and after a join, errors at the two ends of a count, codes for a
  missing value at the minimum or maximum, what the 95% of a bootstrap
  interval means, and the median and quartiles when `gauss_note` says
  skewed.

- `ilm_boot_ci(ci_type = "bca")` warns when its interval cannot be
  relied on, naming the groups and the remedy: below 8 rows, where its
  corrections are estimated too poorly to help (measured: at 3 and 5
  rows the median’s BCa interval covered 70% and 82% against the
  percentile interval’s 79% and 94%), or when its bias correction or
  acceleration is undefined. The intervals themselves are unchanged.

- [`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md)
  takes several columns in `y`, or none for every numeric column besides
  `by`, and returns one long table led by a `variable` column, as
  [`ilm_counts_tb_all()`](https://huttoncp.github.io/illumex/reference/ilm_counts_tb_all.md)
  does. Each column starts from `seed`, so its rows are the ones it gets
  alone; each is checked against
  [`boot::boot.ci()`](https://rdrr.io/pkg/boot/man/boot.ci.html).

- The exploring-data vignette gains four sections: a worked cleaning of
  a messy copy of mtcars, from the copies to the cleaned table checked
  against the original; a median for each group with its BCa interval;
  Anscombe’s four data sets, the same summary drawn four ways; and
  change over time, with what a line hides about how many rows lie
  behind each point.

- [`ilm_copies()`](https://huttoncp.github.io/illumex/reference/ilm_copies.md)
  and
  [`ilm_dupes()`](https://huttoncp.github.io/illumex/reference/ilm_dupes.md)
  say so when rows are copies, and give the call that keeps one of each:
  “22 of 44 rows share their values with another row; ilm_copies(data,
  filter =”first”) keeps one of each, leaving 32.” The call names the
  data and the key columns as they were given.

- [`ilm_wash_df()`](https://huttoncp.github.io/illumex/reference/ilm_wash_df.md)’s
  names follow janitor’s `make_clean_names()`, in base R, and no letter
  is dropped: “%” becomes `percent` and “#” `number` (they were dropped,
  so “% change” became `change`), accented Latin letters become plain
  ones through an explicit table (an accented e becomes e, where before
  the letter was dropped and a word split around it), letters of other
  scripts are kept, acronyms split (`html_parser`), a name starting with
  a digit gains an `x`, an empty one is `x` (it was `v`), and a repeated
  name gains `_2` where it gained `_1`. On 73 test names illumex gives
  janitor 2.2.0’s result for 66; the other 7 are the deliberate
  departures, letters of other scripts and two ligatures.

- `ilm_wash_df(data)` with no other argument is tested on a messy copy
  of mtcars, a tibble, zero rows, all-empty columns and factors. A
  factor column of blanks now counts as empty, as a text one does, and a
  data frame whose every column is empty now has no rows left either.
  Its help says that a text column of whole numbers becomes integer,
  with the values unchanged.

- [`ilm_wash_df()`](https://huttoncp.github.io/illumex/reference/ilm_wash_df.md)
  returns a tibble for a tibble and a data.table for a data.table, as it
  was given (a plain data.frame with `column_to_rownames`, since neither
  keeps row names); any other data frame comes back a data.frame. It
  returned a data.frame for all of them.

- [`ilm_recode_errors()`](https://huttoncp.github.io/illumex/reference/ilm_recode_errors.md)
  no longer changes the type of columns it finds nothing to recode in:
  recoding `"six"` to `"6"` across a data frame turned every numeric
  column into text, because R converts a vector when a text value is
  assigned to none of its elements.

- [`ilm_plot()`](https://huttoncp.github.io/illumex/reference/ilm_plot.md)
  and the named plots
  ([`ilm_plot_histogram()`](https://huttoncp.github.io/illumex/reference/ilm_plot_histogram.md),
  `_density()`, `_box()`, `_violin()`, `_scatter()`, `_bar()`, `_line()`
  and `_stat_error()`, and so
  [`ilm_plot_var()`](https://huttoncp.github.io/illumex/reference/ilm_plot_var.md))
  gain `facet`, a column named as a string the way `by` is:
  `facet = "site"` draws one panel per level. Each is tested against
  tinyplot drawing the same panels from its own formula interface, the
  two images identical byte for byte. A formula (`facet = ~site`) is an
  error that shows the string form. The binned density
  [`ilm_plot()`](https://huttoncp.github.io/illumex/reference/ilm_plot.md)
  switches to above `n_max` points has no panels and says so.

- [`ilm_plot_scatter()`](https://huttoncp.github.io/illumex/reference/ilm_plot_scatter.md)
  gains `trend = "gam"`, `mgcv::gam(y ~ s(x), method = "REML")` with
  mgcv’s credible band, held to mgcv’s own predictions in the tests.
  mgcv, which comes with R, joins Suggests. Its help says how each
  trend’s band is made: lm’s confidence band from
  [`predict.lm()`](https://rdrr.io/r/stats/predict.lm.html), loess’s and
  gam’s fit plus or minus t or z standard errors.

- [`ilm_plot_scatter()`](https://huttoncp.github.io/illumex/reference/ilm_plot_scatter.md)
  with a trend now draws the points with the line over them; it drew the
  line and band alone. The axis is drawn to hold the band as well as the
  points, so a band is no longer cut off at the edge of the plot.

- The named plots title a `by` legend with the column’s name; they
  printed the code that picked the column, such as
  `ilm_col_vec(data, by, "by")`. They gain `legend`, which takes
  anything tinyplot’s does, a title of your own included.

- [`ilm_plot_box()`](https://huttoncp.github.io/illumex/reference/ilm_plot_box.md)
  and
  [`ilm_plot_violin()`](https://huttoncp.github.io/illumex/reference/ilm_plot_violin.md)
  label the horizontal axis with the column’s name; they printed the
  code that picked the column.

- [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  and
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)
  gain `smd`. With `by`, `smd = TRUE` adds each group’s standardised
  difference from the first group, and `smd = "control"` from the group
  named: for a number, the difference in means over the square root of
  the average of the two groups’ variances (Austin 2009); for a binary,
  the difference in proportions over the square root of the average of
  their p(1 - p); for a category of more than two levels, Yang and
  Dalton’s multivariate difference. They agree with tableone’s to 1e-12
  (`dev/studies/make_smd_fixtures.R`).

- `ilm_anomaly(method = "iforest")` names a row’s driver differently:
  each column is replaced by the value the other columns predict for it
  – a number by regression on them, a category by the commonest level
  among the row’s nearest rows – where it was replaced by its median or
  commonest level. Against planted anomalies
  (`dev/studies/driver_redesign.R`, 50 replicates), a row whose category
  contradicts its numbers was attributed to that category for 0.34 to
  0.38 of such rows, where it was 0.17 to 0.25; rows pushed out of a
  column’s range and rare pairings of categories were attributed as well
  or better (0.85 to 0.99, 0.90 to 0.95); a scan takes about half as
  long again. Two in three rows whose category contradicts their numbers
  are still attributed elsewhere, and the help says so. An earlier
  comment’s “94%” for that case was not what the studies measured. Above
  2,000 rows a category’s nearest rows are searched among 2,000 drawn
  under the scan’s seed, which at 10,000 rows gave the same driver as
  searching every row for 0.998 to 1.000 of flagged rows
  (`dev/studies/driver_pool.R`). These rates are the forest’s; the
  default method’s driver, the column with the largest residual, is
  unchanged and has not been measured against planted anomalies.

- [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)
  computes the factor analysis of mixed data itself, rather than through
  PCAmixdata, which is no longer used: the same eigenvalues, coordinates
  and loadings to within 4e-12, faster from 2,000 rows up, and nothing
  to install. Each dimension’s sign is now fixed by a rule – the column
  that loads most on it loads positively – so a coordinate may have the
  opposite sign to before and a map may be mirrored; distances, clusters
  and descriptions are unchanged, though on data with many tied rows,
  such as
  [`ilm_cluster_na()`](https://huttoncp.github.io/illumex/reference/ilm_cluster_na.md)’s
  markers of missingness, k-means may number the same clusters
  differently. The agreement with FactoMineR and PCAmixdata is tested
  against their stored outputs. The method is now called `"famd"` in
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)
  and
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md);
  `"pcamix"`, its former name, is still accepted and means the same, so
  no call breaks.

- The gaussian index (`gauss`, from
  [`ilm_gauss_check()`](https://huttoncp.github.io/illumex/reference/ilm_gauss_check.md)
  and the describe functions) reaches 0 at an excess distance of 0.06
  rather than 0.12, so clear departures sit at the bottom of the scale:
  with 500 rows, t with 3 degrees of freedom scored 0.52 and a
  two-humped mixture 0.14, and now score 0.07 and 0
  (`dev/studies/gauss_cap.R`). Normal data still score 1. The help says
  what the index is for: the size of a departure, while `gauss_note` and
  a plot show its kind. The index and the distance are now kept whole,
  as the describe functions’ values are, and print as before;
  [`ilm_gauss_check()`](https://huttoncp.github.io/illumex/reference/ilm_gauss_check.md)
  returns a list of class `"ilm_gauss"`.

- Results that were plain data frames or lists now carry a class of
  their own, in front of `data.frame` (or `list`):
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md)
  (and a single table from
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)),
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md),
  [`ilm_frame_issues()`](https://huttoncp.github.io/illumex/reference/ilm_frame_issues.md),
  [`ilm_describe_na()`](https://huttoncp.github.io/illumex/reference/ilm_describe_na.md)
  and
  [`ilm_describe_na_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_na_all.md),
  [`ilm_outliers()`](https://huttoncp.github.io/illumex/reference/ilm_outliers.md),
  [`ilm_outliers_all()`](https://huttoncp.github.io/illumex/reference/ilm_outliers_all.md),
  [`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md)
  and
  [`ilm_boot_diff()`](https://huttoncp.github.io/illumex/reference/ilm_boot_diff.md).
  They print, subset and combine as before; what changes is
  [`class()`](https://rdrr.io/r/base/class.html), and
  [`identical()`](https://rdrr.io/r/base/identical.html) against a plain
  data frame.
  [`ilm_outliers_all()`](https://huttoncp.github.io/illumex/reference/ilm_outliers_all.md)
  also keeps the method, the threshold in effect, the grouping and how
  many values each column had checked, and the bootstrap results the
  seed they drew with.

- [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md)’s
  `clusters` (`pct`, `jaccard`, `mean_silhouette`) and
  `ind_cluster$silhouette`, and
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)’s
  `eig` and `var_contrib` on the default method, now hold full
  precision: they were rounded when stored, so `r$eig` and `cl$clusters`
  show more digits than before. Printing rounds as it did, and prints
  the same.
  [`ilm_describe()`](https://huttoncp.github.io/illumex/reference/ilm_describe.md),
  [`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md),
  [`ilm_describe_na()`](https://huttoncp.github.io/illumex/reference/ilm_describe_na.md)
  and
  [`ilm_describe_na_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_na_all.md)
  likewise keep their values whole: `digits` now sets how they print,
  not what they store.

- A function given a seed puts the user’s random-number stream back as
  it leaves – as it was, or absent if it was absent. Every function with
  a `seed` argument set it and left the stream there, so the user’s next
  random draw came out the same whatever came before it. Seeded results
  are unchanged. The seven functions:
  [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md),
  [`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md),
  [`ilm_boot_diff()`](https://huttoncp.github.io/illumex/reference/ilm_boot_diff.md),
  [`ilm_cluster()`](https://huttoncp.github.io/illumex/reference/ilm_cluster.md),
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md),
  `ilm_sim()` and
  [`ilm_var_contrib()`](https://huttoncp.github.io/illumex/reference/ilm_var_contrib.md);
  a test fails if a new seeded function does not do the same. With
  `seed = NULL`,
  [`ilm_anomaly()`](https://huttoncp.github.io/illumex/reference/ilm_anomaly.md),
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md),
  `ilm_sim()` and
  [`ilm_var_contrib()`](https://huttoncp.github.io/illumex/reference/ilm_var_contrib.md)
  now draw from the user’s stream, as the other three already did; they
  called `set.seed(NULL)`, which re-seeds from the clock, so a
  [`set.seed()`](https://rdrr.io/r/base/Random.html) of the user’s own
  before the call fixed nothing. One consequence:
  `ilm_profile(method = "glrm")` without a `seed` used to cluster from
  the stream
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)
  left behind, and so gave the same clusters every time by accident; it
  now draws from the user’s stream, as the default method always did.
  Pass `seed` for a fixed answer.

- [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)
  computes the v-test for a categorical value as FactoMineR’s `catdes()`
  does, from the hypergeometric probability of the cluster’s count,
  rather than by a normal approximation to it; the two differed by up to
  0.18 on a thin level. Numeric v-tests were already the same. Both are
  now held to stored `catdes()` output in the tests, as are
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md)’s
  eigenvalues and coordinates to `FAMD()`’s.

- `ilm_reduce(method = "glrm")` now reports an orthogonal rotation of
  the fitted low-rank model, as principal components are, rather than
  the optimiser’s own factors. Those factors are not unique – any
  rotation of one can be undone in the other – so their dimensions
  overlapped, and a share of variance per dimension double-counted, with
  the cumulative share able to pass 100%. `pct_var` and `cum_pct_var`
  are now shares of the numeric columns’ variance and add up exactly;
  the categorical columns, fitted on the logit scale, get their own
  `pct_categorical` and `cum_pct_categorical`. The reconstruction is
  unchanged and `fit` keeps the original factors, but the coordinates
  and contributions change, and so do any clusters built on a low-rank
  reduction. On numeric data with no penalty the shares now match
  principal components’.

- [`ilm_frame_issues()`](https://huttoncp.github.io/illumex/reference/ilm_frame_issues.md)
  checks the structure that breaks a model matrix and that no pair of
  numeric correlations shows: categorical columns that are the same
  grouping under different labels (`aliased_factors`), one grouping
  inside another (`nested`, which is expected for random effects and a
  trap for fixed ones), categorical pairs with Cramér’s V at or above
  the new `v_cut` (default 0.95, `redundant_categories`), and columns
  that are an exact linear combination of others, found from a pivoted
  QR of the model matrix and named with what they are made of
  (`rank_deficient`). Every row now carries a `remedy`, and an identical
  pair is reported once, as a duplicate, rather than again as collinear.

- The version moves in step with `illume` 0.0.8.9000, which now requires
  `illumex (>= 0.0.8.9000)`.

- Dates are used in clustering rather than dropped.
  [`ilm_reduce()`](https://huttoncp.github.io/illumex/reference/ilm_reduce.md),
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)
  and
  [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)
  gain `time`. By default (`"cycles"`) a date or date-time column
  becomes the time since its earliest value – R’s own number for it,
  which keeps order and spacing in one column – plus the time of day,
  the day of the week, the day of the month and the time of year as
  sine-cosine pairs, so that 23:00 sits next to midnight and December
  next to January; but only the cycles some other column varies with,
  since a cycle nothing else follows is noise the clustering will split
  on. A cycle is let in when that variation stands five standard
  deviations above what shuffled dates give, a bar set from its measured
  errors: at the usual p \< 0.01 chance let a cycle in for 3 of 160 data
  sets with no rhythm, and one such admission took a clustering from
  0.36 to 0.00. `"elapsed"` keeps the time line alone and skips the
  test, for very large data; `"drop"` is the old behaviour. A duration
  is used as its number of days.

- Measured on two known clusters (400 rows, 20 replicates, adjusted Rand
  index): elapsed time costs nothing where the date is irrelevant (0.38
  to 0.36) but cannot see a rhythm; every cycle given unasked took
  recovery to 0.10 where the date meant nothing; the tested cycles left
  it at 0.36 there and raised it from 0.36 to 0.94 for winter against
  summer, 0.93 for night against day, 0.79 for weekends and 0.58 for
  month-ends. Expanding a date into year, month, day and weekday numbers
  instead scored 0.00 to 0.02 in all of those: the year and the date
  count the trend twice and take over the reduction, and a numbered
  month puts December as far from January as it can.

- [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)
  and
  [`ilm_profile_na()`](https://huttoncp.github.io/illumex/reference/ilm_profile_na.md)
  describe each cluster by the original variables that set it apart, in
  their own units, rather than by the reduction’s dimensions:
  “employment is ‘retired’ for 86% of them, against 21% across all rows;
  age is higher: the middle 50% of its values lie between 64 and 72,
  against 29 to 54 across all rows”. The dimension-based sentences named
  which variables a cluster’s position was made of without saying which
  way the cluster lay on them: on a sample with three known subgroups,
  which the clustering recovered almost exactly, two of the three got
  the same sentence word for word. Variables are ranked by a v-test
  against all rows (as FactoMineR’s `catdes()`) and named when it clears
  `vtest_threshold` and the difference is big enough to matter, 0.2
  standard deviations or 10 percentage points – on 1,200 rows a column
  of pure noise cleared 1.96 in two clusters of three. A date is
  described in dates, down to the stretch of a cycle where a cluster
  stands out (“falls on Sat-Sun for 87% of them, against 50% across all
  rows”); markers of missingness as “income is missing for 92% of them”.
  The variables that set no cluster apart are named after the
  paragraphs, or counted when there are many.

- [`ilm_profile()`](https://huttoncp.github.io/illumex/reference/ilm_profile.md)’s
  `characterization` is now one row per cluster and variable (and aspect
  of a date); `frequencies` is new (every value of every categorical
  variable, per cluster, with its count, its share and its share among
  all rows), as is `by_cluster`
  ([`ilm_describe_all()`](https://huttoncp.github.io/illumex/reference/ilm_describe_all.md)
  of the variables, by cluster). `top_n_vars` now caps the variables
  named for one cluster, and defaults to 4.

- [`ilm_var_contrib()`](https://huttoncp.github.io/illumex/reference/ilm_var_contrib.md)
  scores a date on the aspects the clustering used, its time line or a
  cycle, and says which in `type` (“date: day of the week”). Scored on
  the time line alone, a clustering that split on the day of the week
  called its own defining variable no better than chance.

- `print.ilm_var_contrib()` prints a subset of its columns as the plain
  table it is, rather than stopping on a column that is not there.

- A variable that
  [`ilm_var_contrib()`](https://huttoncp.github.io/illumex/reference/ilm_var_contrib.md)
  cannot score, such as a constant column, has no verdict. The advice
  under its table, and under a profile’s print, named such a variable
  “NA” as one that separates the clusters no better than chance, and
  said to drop it; it now leaves it out.

## illumex 0.0.7.9000

- First version: the exploratory half of `illume` 0.0.7.9000, split out
  into a package of its own. Every function keeps its name, its
  arguments and its behaviour, and `illume` attaches `illumex`, so code
  written against `illume` runs unchanged.
- What moved: description and cleaning (`ilm_describe*()`,
  `ilm_counts*()`,
  [`ilm_dupes()`](https://huttoncp.github.io/illumex/reference/ilm_dupes.md),
  [`ilm_copies()`](https://huttoncp.github.io/illumex/reference/ilm_copies.md),
  [`ilm_wash_df()`](https://huttoncp.github.io/illumex/reference/ilm_wash_df.md),
  `ilm_recode_errors*()`,
  [`ilm_translate()`](https://huttoncp.github.io/illumex/reference/ilm_translate.md),
  [`ilm_frame_issues()`](https://huttoncp.github.io/illumex/reference/ilm_frame_issues.md),
  [`ilm_gauss_check()`](https://huttoncp.github.io/illumex/reference/ilm_gauss_check.md));
  bootstrap intervals without a model
  ([`ilm_boot_ci()`](https://huttoncp.github.io/illumex/reference/ilm_boot_ci.md),
  [`ilm_boot_diff()`](https://huttoncp.github.io/illumex/reference/ilm_boot_diff.md));
  outliers and multivariate anomalies; dimension reduction, clustering
  and profiling,
  [`ilm_glrm()`](https://huttoncp.github.io/illumex/reference/ilm_glrm.md)
  included; describing missing values
  ([`ilm_check_missing()`](https://huttoncp.github.io/illumex/reference/ilm_check_missing.md)
  and the `*_na()` functions); the plots of data rather than of a model;
  and the example data, `ilm_sim()`.
- What stayed in `illume`: everything that fits or reads a model,
  including imputation and pooling (`ilm_impute()`, `ilm_mi_pool()`),
  which need one.
- It needs neither TMB nor RTMB. Its only imports are `collapse`,
  `tinyplot` and base R’s own packages, and `cluster`, `isotree` and
  `PCAmixdata` are used where they are installed.
- illumex has a hex sticker of its own. It is shown in the README and on
  the pkgdown site, and the site’s favicons are made from it.
