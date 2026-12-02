data <- refund::DTI[1:5, ]
d1 <- data.frame(data$cca)
d2 <- data.frame(id = data$ID, data$cca)
cca <- tfd(data$cca)

test_that("tf_gather works", {
  expect_s3_class(tf_gather(d1)$cca |> suppressMessages(), "tfd")
  expect_message(tf_gather(d1)$cca, "cca")
  expect_identical(tf_gather(d1)$cca |> suppressMessages(), cca)
  expect_equal(
    tf_gather(d1)$cca |> suppressMessages(),
    tf_gather(data[, 1:8], cca)$cca |> suppressMessages(),
    ignore_attr = TRUE
  )

  expect_identical(tf_gather(d2, -1)$cca |> suppressMessages(), cca)
  expect_identical(tf_gather(d2, -1)$id |> suppressMessages(), d2$id)
  expect_identical(
    tf_gather(d2, -1, key = "nuhnuh")$nuhnuh |>
      suppressMessages(),
    tf_gather(d2, -1)$cca |> suppressMessages()
  )

  expect_identical(
    tf_gather(d2, -id)$cca |> suppressMessages(),
    tf_gather(d2, -1)$cca |> suppressMessages()
  )
  expect_identical(
    tf_gather(d2, starts_with("cca"))$cca |> suppressMessages(),
    tf_gather(d2, -1)$cca |> suppressMessages()
  )

  expect_identical(
    attr(tf_gather(d1, evaluator = tf_approx_spline)$cca, "evaluator_name") |>
      suppressMessages(),
    "tf_approx_spline"
  )

  expect_named(tf_gather(d1) |> suppressMessages(), "cca")
})

test_that("tf_spread works", {
  d <- tibble(g = 1:3, f = tf_rgp(3, 11L))
  expect_equal(
    tf_spread(d, f, sep = NULL)[, -1],
    as.data.frame(as.matrix(d$f)),
    ignore_attr = TRUE
  )
  expect_identical(tf_spread(d, f), tf_spread(d, -g))
  expect_identical(tf_spread(d, f), tf_spread(d))
  expect_warning(
    tf_spread(d, f, arg = seq(0, 1, length.out = 20), sep = NULL),
    "interpolate = FALSE"
  )
  expect_equal(
    suppressWarnings(
      tf_spread(d, f, arg = seq(0, 1, length.out = 20), sep = NULL)[, -1]
    ),
    suppressWarnings(
      as.data.frame(d$f[, seq(0, 1, length.out = 20), interpolate = FALSE])
    ),
    ignore_attr = TRUE
  )
  d$fb <- tfb(tf_rgp(3, 11L), verbose = FALSE) |> suppressWarnings()
  expect_error(tf_spread(d), "More than one")
  expect_equal(
    tf_spread(d, fb, sep = NULL)[, -(1:2)] |> suppressMessages(),
    as.data.frame(as.matrix(d$fb)),
    ignore_attr = TRUE
  )
  set.seed(1312)
  d$fi <- tf_jiggle(tf_rgp(3, 11L))
  tf_spread(d, fi) |>
    expect_warning("no explicit `arg` for irregular") |>
    suppressWarnings()
  tf_spread(d, fi) |>
    expect_warning("interpolate = FALSE") |>
    suppressWarnings()
  expect_true(suppressWarnings(ncol(tf_spread(d, fi)) == 36))
  expect_equal(
    tf_spread(
      d,
      fi,
      arg = seq(0, 1, length.out = 20),
      sep = NULL,
      interpolate = TRUE
    )[, -(1:3)],
    as.data.frame(
      as.matrix(d$fi, arg = seq(0, 1, length.out = 20), interpolate = TRUE)
    ),
    ignore_attr = TRUE
  )
})

test_that("tf_nest works", {
  f1 <- tf_rgp(3, 11L)
  f2 <- tf_rgp(3, 11L)
  data <- dplyr::inner_join(tf_unnest(f1), tf_unnest(f2), by = c("id", "arg"))
  expect_equal(tf_nest(data)$value.x, f1, ignore_attr = TRUE)
  expect_equal(tf_nest(data)$value.y, f2, ignore_attr = TRUE)
  expect_named(tf_nest(data, value.x:value.y), names(tf_nest(data)))
  expect_named(tf_nest(data, -(1:2)), names(tf_nest(data)))

  g <- rnorm(3)
  data <- bind_cols(data, g = rep(g, e = tf_count(f1)))
  expect_error(tf_nest(data |> group_by(g)), "grouped_df")
  expect_identical(tf_nest(data, value.x:value.y)$g, g)
  data <- bind_cols(data, f = rep(rnorm(nrow(data))))
  expect_error(tf_nest(data, value.x:value.y), "Can't nest")
  # a random non-constant covariate is not mistaken for a second grid:
  expect_no_match(
    conditionMessage(tryCatch(
      tf_nest(data, value.x:value.y),
      error = identity
    )),
    "separate evaluation grid"
  )
})

# tidyfun#219
test_that("tf_nest points to nest-and-join for padded data on two grids", {
  set.seed(219)
  d <- dplyr::tibble(
    id = rep(1:3, each = 4),
    time_1 = rep(0:3, 3),
    value_1 = rnorm(12),
    time_2 = rep(c(0, 0, 2, 2), 3),
    value_2 = rep(rnorm(6), each = 2)
  )
  err <- tryCatch(
    tf_nest(d, value_1, value_2, .id = id, .arg = time_1),
    error = identity
  )
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "Can't nest")
  expect_match(conditionMessage(err), "time_2")
  expect_match(conditionMessage(err), "separate evaluation grid")
  expect_match(conditionMessage(err), "join")

  # the documented pattern works and recovers both grids:
  f1 <- d |>
    dplyr::select(id, arg = time_1, value_1) |>
    tf_nest(value_1, .id = id, .arg = arg)
  f2 <- d |>
    dplyr::select(id, arg = time_2, value_2) |>
    dplyr::distinct() |>
    tf_nest(value_2, .id = id, .arg = arg)
  res <- dplyr::left_join(f1, f2, by = "id")
  expect_identical(nrow(res), 3L)
  expect_identical(tf_arg(res$value_1), 0:3)
  expect_equal(tf_arg(res$value_2), c(0, 2))
  expect_equal(
    tf_evaluations(res$value_2)[[1]],
    d$value_2[c(1, 3)],
    ignore_attr = TRUE
  )
})

# weird scoping problem going on -- fixed by assigning
# data to tf_evaluate as evaluated object instead of quoted for now,
# otherwise tfdata is not found inside test environments (related to testthat/#266?)
test_that("tf_unnest works", {
  set.seed(121211)
  f1 <- tf_rgp(3, 11L)
  f2 <- tf_rgp(3, 11L)
  data <- dplyr::inner_join(tf_unnest(f1), tf_unnest(f2), by = c("id", "arg"))
  tfdata <- tf_nest(data)
  expect_identical(NCOL(tf_unnest(tfdata, cols = c(value.x, value.y))), 5L)
  expect_equal(
    as.matrix(tf_unnest(tfdata, cols = c(value.x, value.y))[-c(1, 4)]),
    as.matrix(data[, 2:4]),
    ignore_attr = TRUE
  )
  expect_s3_class(tf_unnest(tfdata, value.x)$value.y, "tfd")
})

# tidyfun#109
test_that("tf_nest / tf_unnest work with numeric id-variables", {
  d <- tf_rgp(10) |> tf_unnest()
  d$id <- as.numeric(d$id) * 10
  nested <- tf_nest(d)
  unnested <- tf_unnest(nested, cols = value)
  expect_equal(d, unnested, ignore_attr = TRUE)
})

# Multivariate (tf_mv) -------------------------------------------------------

test_that("tf_unnest.tf_mv returns wide (id, arg, <components>)", {
  set.seed(1)
  mv <- tfd_mv(list(x = tf_rgp(3, 11L), y = tf_rgp(3, 11L)))
  out <- tf_unnest(mv)
  expect_named(out, c("id", "arg", "x", "y"))
  expect_s3_class(out$id, "ordered")
  expect_equal(nrow(out), 3 * 11)
  # values match the underlying components
  expect_equal(
    sort(out$x),
    sort(as.numeric(unlist(tf_evaluations(tf_component(mv, 1)))))
  )
})

test_that("tf_unnest.tf_mv matches tf::as.data.frame on the native grid", {
  set.seed(2)
  mv <- tfd_mv(list(a = tf_rgp(4, 11L), b = tf_rgp(4, 11L)))
  ours <- tf_unnest(mv)
  ref <- as.data.frame(mv, unnest = TRUE, long = FALSE)
  expect_equal(sort(ours$a), sort(ref$a))
  expect_equal(sort(ours$b), sort(ref$b))
})

test_that("tf_unnest.tf_mv honours a custom arg grid", {
  set.seed(3)
  mv <- tfd_mv(list(x = tf_rgp(3, 11L), y = tf_rgp(3, 11L)))
  out <- tf_unnest(mv, arg = seq(0, 1, length.out = 5))
  expect_equal(nrow(out), 3 * 5)
  expect_setequal(out$arg, seq(0, 1, length.out = 5))
})

test_that("tf_unnest.tf_mv treats arg = NULL as omitted", {
  set.seed(33)
  mv <- tfd_mv(list(x = tf_rgp(3, 11L), y = tf_rgp(3, 11L)))
  omitted <- tf_unnest(mv)
  explicit_null <- tf_unnest(mv, arg = NULL)
  expect_equal(explicit_null, omitted)

  long_omitted <- tidyfun:::.tf_mv_unnest_long(mv)
  long_explicit_null <- tidyfun:::.tf_mv_unnest_long(mv, arg = NULL)
  expect_equal(long_explicit_null, long_omitted)
})

test_that("tf_unnest.tf_mv full-outer-joins misaligned component grids", {
  set.seed(4)
  cx <- tfd(matrix(rnorm(2 * 6), 2), arg = seq(0, 0.6, length.out = 6))
  cy <- tfd(matrix(rnorm(2 * 6), 2), arg = seq(0.4, 1.0, length.out = 6))
  # disjoint component arg ranges -> tf 0.5.0 widens the shared domain
  expect_warning(mv <- tfd_mv(list(x = cx, y = cy)), "Widening domain")
  out <- tf_unnest(mv)
  # union grid -> some rows have NA in exactly one component
  expect_true(any(is.na(out$x) & !is.na(out$y)))
  expect_true(any(is.na(out$y) & !is.na(out$x)))
})

test_that(".tf_mv_unnest_long keeps genuine NA evaluations so lines break", {
  # a curve with an observation gap, evaluated with interpolate = FALSE on a
  # grid covering the gap, yields NA values at the unobserved args; those
  # rows must survive into the long data -- dropping them would make
  # geom_line() connect straight across the gap
  cx <- tfd(list(c(0, 1, 1, 0)), arg = list(c(0, 1, 3, 4)))
  mv <- tfd_mv(list(x = cx, y = cx))
  long <- suppressWarnings(
    tidyfun:::.tf_mv_unnest_long(mv, arg = 0:4, interpolate = FALSE)
  )
  x1 <- long[long$.component == "x", ]
  expect_identical(nrow(x1), 5L)
  expect_true(is.na(x1$value[x1$arg == 2]))
})

test_that(".tf_mv_unnest_long group codes are collision-free", {
  # pasted labels would merge ("a.b", "c") and ("a", "b.c") into "a.b.c"
  set.seed(30)
  fx <- tfd(matrix(rnorm(10), nrow = 2), arg = seq(0, 1, length.out = 5))
  names(fx) <- c("a.b", "a")
  mv <- tfd_mv(list(c = fx, b.c = fx))
  long <- tidyfun:::.tf_mv_unnest_long(mv)
  expect_identical(length(unique(long$.mv_group)), 4L)
})
