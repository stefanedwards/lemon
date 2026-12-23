library(testthat)
library(ggplot2)
library(lemon)

find_ggproto_duplicate_members <- function(expr) {
  dups <- character(0)
  walk <- function(e) {
    if (!is.call(e)) {
      return()
    }
    fn <- e[[1]]
    is_ggproto <- identical(fn, as.name("ggproto")) ||
      (is.call(fn) && identical(fn[[1]], as.name("::")) &&
        identical(fn[[3]], as.name("ggproto")))
    if (is_ggproto) {
      nms <- names(as.list(e)[-1])
      dups <<- c(dups, nms[duplicated(nms) & nzchar(nms)])
    }
    for (i in seq_along(e)) {
      walk(e[[i]])
    }
  }
  walk(expr)
  unique(dups)
}

test_that("ggproto definitions have no duplicate member names", {
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir), "Source R directory not available")

  r_files <- list.files(r_dir, pattern = "\\.[rR]$", full.names = TRUE)
  expect_gt(length(r_files), 0)

  for (path in r_files) {
    exprs <- parse(path, keep.source = FALSE)
    dups <- unlist(lapply(exprs, find_ggproto_duplicate_members))
    expect_equal(dups, character(0), info = basename(path))
  }
})

test_that("geom_siderange builds and renders", {
  expect_s3_class(GeomSideRange, "Geom")
  expect_s3_class(GeomSideRange, "ggproto")
  expect_true(all(c("colour", "size", "linetype", "alpha", "stroke", "fill") %in% names(GeomSideRange$default_aes)))

  p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
    geom_point() +
    geom_siderange(start = 19, end = 22)

  expect_s3_class(p, "ggplot")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_s3_class(ggplot2::ggplotGrob(p), "gtable")
})
