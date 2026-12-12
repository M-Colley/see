skip_if_not_installed("performance")
skip_if_not_installed("ggdist")
skip_if_not_installed("ggrepel")

test_that("type = 'violin' shows univariate outliers with labels", {
  d <- rbind(mtcars[1:4], 42, 55)
  d$ID <- paste0("r", seq_len(nrow(d)))
  x <- performance::check_outliers(d, method = "zscore_robust", ID = "ID")
  p <- plot(x, type = "violin")
  expect_s3_class(p, "ggplot")
  expect_identical(levels(p$data$Variable), c("mpg", "cyl", "disp", "hp"))
  # one row per variable and observation
  expect_identical(nrow(p$data), nrow(d) * 4L)
  out <- p$data[p$data$Outlier, ]
  expect_identical(
    sort(unique(out$Label)),
    sort(unique(unlist(lapply(attr(x, "outlier_var")$zscore_robust, `[[`, "ID"))))
  )
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomTextRepel"), logical(1))))
  expect_false(any(vapply(
    plot(x, type = "violin", show_labels = FALSE)$layers,
    function(l) inherits(l$geom, "GeomTextRepel"),
    logical(1)
  )))
})

test_that("type = 'violin' uses row numbers without ID and accepts vectors", {
  d <- rbind(mtcars[1:4], 42, 55)
  p <- plot(performance::check_outliers(d$mpg, method = "zscore"), type = "violin")
  expect_s3_class(p, "ggplot")
  expect_identical(sort(p$data$Label[p$data$Outlier]), "34")
})

test_that("type = 'violin' flags outliers of several univariate methods", {
  d <- rbind(mtcars[1:4], 42, 55)
  p <- plot(
    performance::check_outliers(d, method = c("zscore", "iqr")),
    type = "violin"
  )
  expect_true(all(c(33, 34) %in% p$data$Row[p$data$Outlier]))
})

test_that("type = 'violin' groups grouped data frames", {
  d <- rbind(mtcars[1:4], 42, 55)
  d$g <- rep_len(c("a", "b"), nrow(d))
  x <- performance::check_outliers(
    datawizard::data_group(d, "g"),
    method = "zscore"
  )
  p <- plot(x, type = "violin")
  expect_identical(levels(p$data$Group), c("a", "b"))
  expect_identical(p$labels$x, "g")
  # row 33 is in group a and row 34 in group b
  out <- p$data[p$data$Outlier, ]
  expect_identical(unique(out$Group[out$Row == 33]), factor("a", levels = c("a", "b")))
  expect_identical(unique(out$Group[out$Row == 34]), factor("b", levels = c("a", "b")))
})

test_that("type = 'violin' errors for multivariate methods", {
  expect_error(
    plot(
      performance::check_outliers(mtcars[1:4], method = "mahalanobis"),
      type = "violin"
    ),
    regex = "univariate"
  )
})
