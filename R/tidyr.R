#' Gather all columns representing functional measurements into a `tfd`-object
#'
#' Similar in spirit to [tidyr::gather()], but does NOT put the values in the
#' gathered columns into one very long "value"-column while labeling the different
#' original columns in a very long "key"-column -- instead it creates a `tfd`-column
#' containing the functional measurements of the columns given in `...`.
#'
#' @param data a data frame -- note that `dplyr` does not handle matrix columns well,
#'    if `data` contains more than one of those, `tf_gather` will fail...
#' @param ... A selection of columns to collect as a `tfd` object. Each column
#'   represents measurements of a functional variable at a specific `arg`-val.
#'   Can also be the name of a matrix-valued column, but see above.
#'   If empty, all variables are selected. You can supply bare variable names,
#'   select all variables between x and z with x:z, exclude y with -y. For more
#'   options, see the [dplyr::select()] documentation.
#' @param key the name of the created `tfd`-column. Defaults to `".tfd"`, but
#'   the function will try to guess the name based on the column names of the
#'   gathered columns in this case. If a common prefix of all column names
#'   is found, this is used instead. You also get a message about this.
#' @param arg optional. Argument values for the functions. If not provided, will be guessed from the column names as well.
#'   See also [tf::tfd()].
#' @param evaluator optional. A function accepting arguments x, arg, evaluations. See [tf::tfd()] for details.
#' @param domain optional. Range of possible `arg`-values. See [tf::tfd()] for details.
#' @returns a modified `data.frame` with a `tfd` column replacing the `...`.
#' @import dplyr
#' @export
#' @seealso [dplyr::select()]
#' @family tidyfun data wrangling functions
#' @examples
#' d <- tf_spread(growth[1:5, ]) |> dplyr::mutate(id = 1:dplyr::n())
#' dplyr::glimpse(d)
#' # tidyselect syntax for column selection:
#' tf_gather(d, starts_with("height"))
#' tf_gather(d, height_1:height_18)
#' tf_gather(d, -gender, -id)
#' # custom key name and arg values:
#' tf_gather(d, starts_with("height"), key = "height")
#' tf_gather(d, starts_with("height"), arg = seq(0, 1, length.out = 31))
tf_gather <- function(
  data,
  ...,
  key = ".tfd",
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear
) {
  key_var <- as_name(enexpr(key))
  search_key <- isTRUE(key == ".tfd")
  if (...length() == 0) {
    gather_vars <- names(data)
  } else {
    gather_vars <- names(eval_select(expr(c(...)), data))
  }
  if (is_empty(gather_vars)) {
    return(data)
  }
  # turn matrix column into regular columns:
  if (
    length(gather_vars) == 1 && is.matrix(data[[gather_vars]]) && search_key
  ) {
    key_var <- gather_vars
    search_key <- FALSE
    cli::cli_inform("creating new {.cls tfd}-column {.val {key_var}}")
  }

  tfd_data <- data |>
    select(all_of(gather_vars)) |>
    as.matrix()
  if (search_key) {
    # see also find_arg: will interpret separating-dashes as minus-signs
    # regex adapted from https://www.regular-expressions.info/floatingpoint.html
    found_key <- unique(sub(
      "[-+]?(0|(0\\.[0-9]+)|([1-9][0-9]*\\.?[0-9]*))([eE][-+]?[0-9]+)?$",
      "",
      colnames(tfd_data)
    ))
    # assume trailing 0's are padding:
    found_key <- sub("[0]+$", "", found_key)
    # assume trailing punctuation is separator:
    found_key <- sub("[[:punct:]]$", "", found_key)
    # check again for uniqueness of resulting value ...
    found_key <- unique(found_key)
    if (length(found_key) == 1 && all(found_key != "")) {
      key_var <- found_key
      cli::cli_inform("creating new {.cls tfd}-column {.val {key_var}}")
    }
  }

  data |>
    select(-all_of(gather_vars)) |>
    mutate(
      !!key_var := tfd(
        tfd_data,
        arg = arg,
        domain = domain,
        evaluator = {{ evaluator }}
      )
    )
}

#' Spread a `tf`-column into many columns representing the
#' function evaluations.
#'
#' Similar in spirit to [tidyr::spread()], but does NOT shorten,
#' just widens the data frame  -- a `tf`-column is spread out into many columns
#' containing the functional measurements.
#'
#' @param data a data frame with at least one `tf`-column
#' @param value the name of the `tf`-column to 'spread'/evaluate.
#'   You can supply bare variable names etc., see the [dplyr::select()]
#'   documentation. Also works without this if there's only one `tf` in `data`,
#'   see examples.
#' @param arg (Semi-)optional. A vector of `arg`-values on which to evaluate the
#'   functions. If not provided, uses the default `arg`s. Should be
#'   specified for `tf_irreg`, otherwise *all* observed gridpoints are used for
#'   *every* function.
#' @param sep separating character used to create column names for the new columns,
#'   defaults to `"_"` for column names "<name of the `tf`>_<`arg`-value>".
#'   Set to NULL to get column names that only contain the `arg`-value.
#' @param interpolate `interpolate`-argument for evaluating the functional data.
#'   Defaults to FALSE, i.e., `tfd`s are *not* inter/extrapolated on unobserved
#'    `arg`-values.
#' @returns a wider dataframe with the `tf`-column spread out into many columns
#'   each containing the functional measurements for one `arg`-value.
#' @importFrom tidyselect vars_pull
#' @export
#' @family tidyfun data wrangling functions
#' @examples
#' d <- dplyr::tibble(g = 1:3)
#' d$f <- tf_rgp(3, 11L)
#' tf_spread(d, f)
#' tf_spread(d, -g)
#' tf_spread(d)
tf_spread <- function(data, value, arg, sep = "_", interpolate = FALSE) {
  if (missing(value)) {
    tf_cols <- which(map_lgl(data, is_tf))
    if (length(tf_cols) == 0) {
      cli::cli_warn(
        "{.arg value} {.val {tf_var}} is not a column of class {.cls tf}. Nothing's happening here."
      )
      return(data)
    }
    if (length(tf_cols) == 1) {
      value <- tf_cols
    } else {
      cli::cli_abort(
        "More than one {.cls tf} found, specify which one to spread in {.arg value}."
      )
    }
  }
  tf_var <- vars_pull(names(data), !!enquo(value))
  tf <- data[[tf_var]]
  if (!is_tf(tf)) {
    cli::cli_warn(
      "{.arg value} {.val {tf_var}} is not a column of class {.cls tf}. Nothing's happening here."
    )
    return(data)
  }
  if (missing(arg)) {
    arg <- tf_arg(tf)
    if (is_irreg(tf)) {
      arg <- unlist(arg, use.names = TRUE) |> unique() |> sort()
      cli::cli_warn(
        "no explicit {.arg arg} for irregular {.val {tf_var}} provided -- using all {length(arg)}, distinct observed argument values.",
      )
    }
  }
  tf_eval <- tf[, arg, matrix = TRUE, interpolate = interpolate] |>
    as.data.frame()
  if (!is.null(sep)) {
    colnames(tf_eval) <- paste0(tf_var, sep, arg)
  }
  data |>
    select(-all_of(tf_var)) |>
    bind_cols(tf_eval)
}

# ------------------------------------------------------------------------------

#' Turn "long" tables into tidy data frames with `tf`-objects
#'
#' Similar in spirit to [tidyr::nest()]. This turns tables in "long" format,
#' where one column (`.id`) defines the unit of observation, one column (`.arg`)
#' defines the evaluation grids of the functional observations, and other columns (`...`)
#' define the values of the functions at those points into a (much shorter) table containing
#' `tfd`-objects. All other variables are checked for constancy over `.id` and
#' appended as well.
#'
#' All columns selected in `...` are evaluated on the **same** grid: the one
#' given by `.arg`. `domain` and `evaluator` are the only properties that can
#' differ between them. To set them per column, supply `evaluator` as a
#' character vector or a list and `domain` as a list of length-2 numeric
#' vectors, each with one entry per column
#' (e.g. `domain = list(c(0, 1), c(0, 10))`); a single `evaluator` or `domain`
#' is used for all columns.
#'
#' To nest functions that were observed on *different* grids, call `tf_nest()`
#' once per grid and join the results on `.id` (see examples). This includes
#' "padded" data where a second variable and its own `arg` column are repeated
#' to fill up the rows of a finer grid.
#'
#' @param data a data frame
#' @param ... A selection of columns. If empty, all variables except the
#'   `.id` and `.arg` columns are selected. You can supply bare variable names,
#'   select all variables between `x` and `z` with `x:z`, exclude `y` with `-y`.
#'   For more options, see the [dplyr::select()] documentation.
#' @param .id the (bare or quoted) name of the column defining the different
#'   observations. Defaults to "id".
#' @param .arg the (bare or quoted) name of the column defining the `arg`-values
#'   of the observed functions. Defaults to "arg".
#' @inheritParams tf_gather
#' @param evaluator the evaluator of the new `tfd` columns, see [tf::tfd()]:
#'   a function with arguments `x`, `arg`, `evaluations`, or the name of such
#'   a function as a string. A character vector or a list of functions and / or
#'   strings with one entry per column sets them separately (`NULL` entries
#'   mean linear interpolation).
#'   The names of functions in \pkg{tf} (`"tf_approx_linear"`, ...) always
#'   mean those; any other string is looked up as a function in the
#'   environment `tf_nest()` is called from. If that is not where the function
#'   is defined (e.g. in `lapply(dfs, tf_nest, evaluator = ...)`), supply the
#'   function itself. Evaluators other than the ones exported by \pkg{tf}
#'   require \pkg{tf} 0.6.0 or newer.
#' @returns a data frame with (at least) `.id` and `tfd` columns
#' @export
#' @family tidyfun data wrangling functions
#' @seealso [tfd()] for details on `domain` and `evaluator`.
#' @examples
#' d <- dplyr::tibble(id = rep(1:3, each = 5), arg = rep(1:5, 3), value = rnorm(15))
#' tf_nest(d, .id = id, .arg = arg)
#'
#' # two variables observed on different grids, in "padded" long format:
#' # value_2 is observed on a coarser grid (time_2), and its rows are repeated
#' # to fill up the rows of the finer grid of value_1 (time_1).
#' d2 <- dplyr::tibble(
#'   id = rep(1:2, each = 4),
#'   time_1 = rep(0:3, 2),
#'   value_1 = rnorm(8),
#'   time_2 = rep(c(0, 0, 2, 2), 2),
#'   value_2 = rep(rnorm(4), each = 2)
#' )
#' # nest each grid separately, then join on the id:
#' f1 <- d2 |>
#'   dplyr::select(id, arg = time_1, value_1) |>
#'   tf_nest(value_1, .id = id, .arg = arg)
#' f2 <- d2 |>
#'   dplyr::select(id, arg = time_2, value_2) |>
#'   dplyr::distinct() |> # undo the padding
#'   tf_nest(value_2, .id = id, .arg = arg)
#' dplyr::left_join(f1, f2, by = "id")
tf_nest <- function(
  data,
  ...,
  .id = "id",
  .arg = "arg",
  domain = NULL,
  evaluator = "tf_approx_linear"
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be data frame, not {.obj_type_friendly {data}}."
    )
  }
  if (inherits(data, "grouped_df")) {
    cli::cli_abort(c(
      "{.fn tf_nest} does not work for {.cls grouped_df}.",
      i = "{.fn ungroup} your data before nesting."
    ))
  }
  arg_var <- as_name(enexpr(.arg))
  id_var <- as_name(enexpr(.id))
  if (...length() == 0) {
    value_vars <- setdiff(names(data), c(id_var, arg_var))
  } else {
    value_vars <- names(eval_select(expr(c(...)), data))
  }
  n_value_vars <- length(value_vars)
  if (n_value_vars == 0) {
    return(data)
  }
  # homogenize inputs:
  evaluator <- nest_evaluators(evaluator, n_value_vars, env = caller_env())
  if (!is.list(domain)) {
    domain <- replicate(n_value_vars, domain, simplify = FALSE)
  } else {
    if (!length(domain) %in% c(1, n_value_vars)) {
      cli::cli_abort(
        "{.arg domain} length must be 1 or {n_value_vars}, not {length(domain)}."
      )
    }
  }

  remaining <- setdiff(names(data), c(id_var, arg_var, value_vars))
  # check that nesting is possible without information loss
  ret <- data |>
    select(all_of(c(id_var, remaining))) |>
    group_by(across(all_of(id_var)))
  not_constant <- ret |>
    summarise(across(everything(), n_distinct)) |>
    select(-all_of(id_var)) |>
    summarise(across(everything(), \(x) !all(x == 1L))) |>
    select(where(isTRUE))
  if (ncol(not_constant) > 0) {
    grid_like <- find_second_grids(
      data,
      names(not_constant),
      value_vars,
      id_var
    )
    cli::cli_abort(c(
      "Can't nest - columns {.val {names(not_constant)}} are not constant for all levels of {.arg id}.",
      i = if (length(grid_like)) {
        paste(
          "{.val {grid_like}} look{?s/} like {?a/} separate evaluation grid{?s}:",
          "all columns in {.arg ...} share the grid given by {.arg .arg}."
        )
      },
      i = if (length(grid_like)) {
        paste(
          "Nest each grid separately and join the results on {.arg .id},",
          "see the examples in {.topic tidyfun::tf_nest}."
        )
      }
    ))
  }

  # keep first line of every id-level:
  ret <- ret |> slice(1) |> ungroup()

  tfd_list <- pmap(
    list(value_vars, evaluator, domain),
    function(x, y, z) {
      data |>
        select(all_of(c(id_var, arg_var, x))) |>
        tfd(evaluator = !!y, domain = z)
    }
  )
  names(tfd_list) <- value_vars
  # re-index to make sure order is correct,
  # use <character> index so that numeric ids are interpreted correctly
  # as names (f["1000",]), not index positions (f[1000, ])
  id_index <- ret |> pull(id_var) |> as.character()
  for (v in value_vars) {
    ret[[v]] <- tfd_list[[v]][id_index, ]
  }
  ret
}

# The evaluators for the columns nested by tf_nest(), as a list of things to
# hand to tfd(): the name of one of tf's own evaluators or a function
# (NULL entries mean the default, linear interpolation).
# tf's evaluators are passed on by name (also when given as functions), so
# that these work with any version of tf and always mean tf's functions.
# Any other string is looked up as a function in `env`, the environment
# tf_nest() was called from, because tfd() cannot see that environment.
nest_evaluators <- function(evaluator, n, env, call = caller_env()) {
  if (is.function(evaluator)) {
    evaluator <- list(evaluator)
  }
  evaluator <- as.list(evaluator)
  if (!length(evaluator) %in% c(1, n)) {
    cli::cli_abort(
      "{.arg evaluator} length must be 1 or {n}, not {length(evaluator)}.",
      call = call
    )
  }
  valid <- map_lgl(evaluator, \(e) {
    is.null(e) || is.function(e) || is_string(e)
  })
  if (!all(valid)) {
    cli::cli_abort(
      "{.arg evaluator} must be a function or the name of one, or a list or
       character vector of these.",
      call = call
    )
  }
  tf_ns <- asNamespace("tf")
  tf_evaluators <- grep("^tf_approx_", getNamespaceExports("tf"), value = TRUE)
  map(evaluator, \(e) {
    if (is.null(e)) {
      return("tf_approx_linear")
    }
    if (is_string(e)) {
      if (exists(e, envir = tf_ns, mode = "function", inherits = FALSE)) {
        return(e)
      }
      name <- e
      e <- get0(name, envir = env, mode = "function")
      if (is.null(e)) {
        cli::cli_abort(
          "Can't find a function {.val {name}} to use as {.arg evaluator}.",
          call = call
        )
      }
    }
    is_tf_evaluator <- map_lgl(tf_evaluators, \(name) {
      identical(e, get(name, envir = tf_ns))
    })
    if (any(is_tf_evaluator)) {
      return(tf_evaluators[is_tf_evaluator][1])
    }
    if (package_version(getNamespaceVersion("tf")) < "0.6.0") {
      cli::cli_abort(
        c(
          "Evaluators other than the ones exported by {.pkg tf} need {.pkg tf} 0.6.0 or newer.",
          i = "Installed: {.pkg tf} {getNamespaceVersion('tf')}."
        ),
        call = call
      )
    }
    e
  })
}

# Which of the non-constant columns `candidates` look like a second `arg`-grid
# of one of the `value_vars`? That is the case for "padded" data, where a
# variable observed on a coarser grid is repeated to fill up the rows of the
# finer grid: some value column is then constant within each (id, candidate)
# combination, and these combinations occur more than once.
find_second_grids <- function(data, candidates, value_vars, id_var) {
  is_grid <- function(g) {
    if (!is.numeric(data[[g]])) {
      return(FALSE)
    }
    keys <- data[, c(id_var, g)]
    if (!anyDuplicated(keys)) {
      return(FALSE)
    }
    any(map_lgl(value_vars, \(v) {
      n_per_key <- data |>
        group_by(across(all_of(c(id_var, g)))) |>
        summarise(n = n_distinct(.data[[v]]), .groups = "drop")
      all(n_per_key$n == 1L)
    }))
  }
  candidates[map_lgl(candidates, is_grid)]
}

#-------------------------------------------------------------------------------

#' Turn (data frames with) `tf`-objects / list columns into "long" tables.
#'
#' Similar in spirit to [tidyr::unnest()], the reverse of [tf_nest()].
#' The `tf`-method simply turns a single `tfd` or `tfb` vector into a "long" [tibble::tibble()].
#' For a multivariate `tf_mv` vector (functions \eqn{R \to R^d}{R -> R^d}) the
#' `tf_mv`-method returns a "wide" long table with one value column per output
#' dimension: `(id, arg, <component 1>, ..., <component d>)`.
#'
#' - Caution: this uses slightly different defaults for names of unnested columns
#'   than `tidyr::unnest()`.
#' - For `data.frames`, include an ID column with a unique row identifier before
#'   unnesting. Without it, arg-value pairs cannot be matched back to their
#'   original functions after unnesting.
#'
#' @param data a data.frame or a `tf`-object
#' @param arg optional values for the `arg` argument of
#'   [tf::tf_evaluate()]
#' @param interpolate return function values for `arg`-values not on original grid?
#'   Defaults to `TRUE`.
#' @param ... not used currently
#' @inheritParams tidyr::unnest
#' @returns a "long" data frame with `tf`-columns expanded into `arg, value`-
#'   columns.
#' @seealso [tf_evaluate.data.frame()]
#' @export
#' @family tidyfun data wrangling functions
#' @examples
#' d <- dplyr::tibble(id = 1:3)
#' d$f <- tf_rgp(3, 11L)
#' tf_unnest(d, f)
tf_unnest <- function(data, cols, arg, interpolate = TRUE, ...) {
  UseMethod("tf_unnest")
}

#' @export
#' @importFrom tibble tibble
#' @importFrom tidyr unnest
#' @rdname tf_unnest
tf_unnest.tf <- function(data, cols, arg, interpolate = TRUE, ...) {
  if (missing(arg) || is.null(arg)) {
    arg <- tf::ensure_list(tf_arg(data))
  }
  tmp <- data[, arg, matrix = FALSE, interpolate = interpolate]
  id <- unique_id(names(data)) %||% seq_along(data)
  id <- ordered(id, levels = id) # don't reshuffle
  tidyr::unnest(tibble::tibble(id = id, data = tmp), cols = data)
}

#' @export
#' @rdname tf_unnest
tf_unnest.tf_mv <- function(data, cols, arg, interpolate = TRUE, ...) {
  # "wide" long form: (id, arg, <comp_1>, ..., <comp_d>). Delegates to tf's
  # grids = "component" export (tf >= 0.5.0): each component is evaluated
  # strictly on its own grid (or `arg`), so a component is NA wherever it was
  # not actually observed/evaluated -- no values are interpolated at the
  # *other* components' args (which grids = "union" would do).
  if (missing(arg)) arg <- NULL
  out <- as.data.frame(
    data,
    unnest = TRUE,
    long = FALSE,
    grids = "component",
    arg = arg,
    interpolate = interpolate
  )
  # tidyfun's id contract is an ordered factor (appearance order), as in
  # tf_unnest.tf
  out$id <- ordered(out$id, levels = levels(out$id))
  tibble::as_tibble(out)
}

# Long form with one row per (id, arg, component):
# (id, arg, .component, value, .mv_group). `.component` is an ordered factor
# over the component names, `.mv_group` an ordered factor over id x component
# (one group per curve and component). Delegates to tf's grids = "component"
# long export -- NOT the union-grid default and NOT a pivot of the wide
# schema: pivoting would create structural NA rows (component unobserved at
# another component's arg) that must be dropped, and dropping them also
# removes *genuine* missing evaluations, so geom_line() would connect
# straight across actually-missing intervals instead of breaking there.
# The component export has no structural rows, and genuine NAs stay in.
# Used to drive value-vs-arg geoms.
.tf_mv_unnest_long <- function(data, arg = NULL, interpolate = TRUE) {
  nms <- names(tf_components(data))
  long <- as.data.frame(
    data,
    unnest = TRUE,
    long = TRUE,
    grids = "component",
    arg = arg,
    interpolate = interpolate
  )
  names(long)[names(long) == "component"] <- ".component"
  long$id <- ordered(long$id, levels = levels(long$id))
  long$.component <- ordered(long$.component, levels = nms)
  # group-contiguous, arg-sorted within each (id, component) path
  long <- long[order(long$id, long$.component, long$arg), , drop = FALSE]
  # collision-free integer interaction code: pasted "id.component" labels can
  # merge distinct pairs (e.g. ("a.b", "c") and ("a", "b.c"))
  grp <- (as.integer(long$id) - 1L) * length(nms) + as.integer(long$.component)
  long$.mv_group <- ordered(grp, levels = sort(unique(grp)))
  tibble::as_tibble(long)
}

#' @export
#' @rdname tf_unnest
tf_unnest.data.frame <- function(
  data,
  cols,
  arg,
  interpolate = TRUE,
  keep_empty = FALSE,
  ptype = NULL,
  names_sep = "_",
  names_repair = "check_unique",
  ...
) {
  if (missing(cols)) {
    tf_cols <- names(data)[map_lgl(data, is_tf)]
    cols <- expr(!!!syms(tf_cols))
    cli::cli_warn(
      "{.arg cols} is now required. Please use {.code cols = {expr_text(cols)}}"
    )
  }

  ret <- tf_evaluate.data.frame(data, {{ cols }}, arg = arg) |>
    tidyr::unnest(
      cols = {{ cols }},
      keep_empty = keep_empty,
      ptype = ptype,
      names_sep = names_sep,
      names_repair = names_repair
    )
  ret
}
