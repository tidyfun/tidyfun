# Turn "long" tables into tidy data frames with `tf`-objects

Similar in spirit to
[`tidyr::nest()`](https://tidyr.tidyverse.org/reference/nest.html). This
turns tables in "long" format, where one column (`.id`) defines the unit
of observation, one column (`.arg`) defines the evaluation grids of the
functional observations, and other columns (`...`) define the values of
the functions at those points into a (much shorter) table containing
`tfd`-objects. All other variables are checked for constancy over `.id`
and appended as well.

## Usage

``` r
tf_nest(
  data,
  ...,
  .id = "id",
  .arg = "arg",
  domain = NULL,
  evaluator = "tf_approx_linear"
)
```

## Arguments

- data:

  a data frame

- ...:

  A selection of columns. If empty, all variables except the `.id` and
  `.arg` columns are selected. You can supply bare variable names,
  select all variables between `x` and `z` with `x:z`, exclude `y` with
  `-y`. For more options, see the
  [`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html)
  documentation.

- .id:

  the (bare or quoted) name of the column defining the different
  observations. Defaults to "id".

- .arg:

  the (bare or quoted) name of the column defining the `arg`-values of
  the observed functions. Defaults to "arg".

- domain:

  optional. Range of possible `arg`-values. See
  [`tf::tfd()`](https://tidyfun.github.io/tf/reference/tfd.html) for
  details.

- evaluator:

  the evaluator of the new `tfd` columns, see
  [`tf::tfd()`](https://tidyfun.github.io/tf/reference/tfd.html): a
  function with arguments `x`, `arg`, `evaluations`, or the name of such
  a function as a string. A character vector or a list of functions and
  / or strings with one entry per column sets them separately (`NULL`
  entries mean linear interpolation). The names of functions in tf
  (`"tf_approx_linear"`, ...) always mean those; any other string is
  looked up as a function in the environment `tf_nest()` is called from.
  If that is not where the function is defined (e.g. in
  `lapply(dfs, tf_nest, evaluator = ...)`), supply the function itself.
  Evaluators other than the ones exported by tf require tf 0.6.0 or
  newer.

## Value

a data frame with (at least) `.id` and `tfd` columns

## Details

All columns selected in `...` are evaluated on the **same** grid: the
one given by `.arg`. `domain` and `evaluator` are the only properties
that can differ between them. To set them per column, supply `evaluator`
as a character vector or a list and `domain` as a list of length-2
numeric vectors, each with one entry per column (e.g.
`domain = list(c(0, 1), c(0, 10))`); a single `evaluator` or `domain` is
used for all columns.

To nest functions that were observed on *different* grids, call
`tf_nest()` once per grid and join the results on `.id` (see examples).
This includes "padded" data where a second variable and its own `arg`
column are repeated to fill up the rows of a finer grid.

## See also

[`tfd()`](https://tidyfun.github.io/tf/reference/tfd.html) for details
on `domain` and `evaluator`.

Other tidyfun data wrangling functions:
[`tf_evaluate.data.frame()`](https://tidyfun.github.io/tidyfun/reference/tf_evaluate.data.frame.md),
[`tf_gather()`](https://tidyfun.github.io/tidyfun/reference/tf_gather.md),
[`tf_spread()`](https://tidyfun.github.io/tidyfun/reference/tf_spread.md),
[`tf_unnest()`](https://tidyfun.github.io/tidyfun/reference/tf_unnest.md)

## Examples

``` r
d <- dplyr::tibble(id = rep(1:3, each = 5), arg = rep(1:5, 3), value = rnorm(15))
tf_nest(d, .id = id, .arg = arg)
#> # A tibble: 3 × 2
#>      id     value
#>   <int> <tfd_reg>
#> 1     1     ▄▂▁█▇
#> 2     2     ▄▄▃█▅
#> 3     3     ▃▂▅▆█

# two variables observed on different grids, in "padded" long format:
# value_2 is observed on a coarser grid (time_2), and its rows are repeated
# to fill up the rows of the finer grid of value_1 (time_1).
d2 <- dplyr::tibble(
  id = rep(1:2, each = 4),
  time_1 = rep(0:3, 2),
  value_1 = rnorm(8),
  time_2 = rep(c(0, 0, 2, 2), 2),
  value_2 = rep(rnorm(4), each = 2)
)
# nest each grid separately, then join on the id:
f1 <- d2 |>
  dplyr::select(id, arg = time_1, value_1) |>
  tf_nest(value_1, .id = id, .arg = arg)
f2 <- d2 |>
  dplyr::select(id, arg = time_2, value_2) |>
  dplyr::distinct() |> # undo the padding
  tf_nest(value_2, .id = id, .arg = arg)
dplyr::left_join(f1, f2, by = "id")
#> # A tibble: 2 × 3
#>      id   value_1   value_2
#>   <int> <tfd_reg> <tfd_reg>
#> 1     1      ▃▁▁█        ▁▇
#> 2     2      ▄▃█▂        ▅█
```
