context("common chunk comparisons (#258)")

# Independent reference for the former per-group matrix comparison.
common_chunks_reference <- function(x, sizes, counts){
  chunks <- split(x, rep(seq_along(sizes), sizes))
  groups <- split(chunks, rep(seq_along(counts), counts))
  values <- lapply(groups, function(parts){
    flat <- unlist(parts, use.names=FALSE)
    if(length(unique(lengths(parts))) == 1L){
      m <- matrix(flat, nrow=length(parts[[1]]))
      value <- apply(m, 1, function(row) row[!is.na(row)][1])
      if(length(unique(value)) == 1L) value <- value[1]
      list(common=value, ok=all(m == value, na.rm=TRUE))
    }else{
      list(common=flat[1], ok=length(unique(flat)) == 1L)
    }
  })
  list(common=lapply(values, `[[`, "common"),
       is.common=vapply(values, `[[`, logical(1), "ok"))
}

check_common_chunks <- function(x, sizes, counts){
  expected <- common_chunks_reference(x, sizes, counts)
  actual <- animint2:::common_chunks_cpp(x, as.integer(sizes), as.integer(counts))
  expect_identical(actual$is.common, unname(expected$is.common))
  # Values of non-common groups are discarded by getCommonChunk.
  keep <- which(actual$is.common)
  expect_identical(actual$common[keep], unname(expected$common[keep]))
}

test_that("equal and unequal chunks preserve missingness and scalar recycling", {
  for(x in list(c(1, 2, 1, 2), c(NA, 2, 1, NA), c(NA, NA, NA, NA),
                c(NaN, NA, NA, NaN), c(Inf, -Inf, Inf, -Inf),
                c(1, 2, 2, 1), c(0, -0, 0, -0),
                c(TRUE, NA, NA, FALSE), c(1L, NA, 1L, 2L))){
    check_common_chunks(x, c(2, 2), 2)
    check_common_chunks(x, c(1, 3), 2)
    check_common_chunks(x, c(2, 2), c(1, 1))
  }
  check_common_chunks(rep(3L, 5), c(2, 3), 2)
  check_common_chunks(rep(NA_real_, 5), c(2, 3), 2)
  check_common_chunks(rep(NaN, 5), c(2, 3), 2)
  check_common_chunks(c(NA_real_, NaN, NaN), c(1, 2), 2)
})

test_that("randomized groups agree with the matrix reference", {
  set.seed(258)
  for(i in seq_len(100)){
    counts <- sample(1:4, 6, replace=TRUE)
    sizes <- sample(1:5, sum(counts), replace=TRUE)
    for(pool in list(c(NA, -Inf, Inf, NaN, 0, 1, 2),
                     c(NA_integer_, 0L, 1L), c(NA, TRUE, FALSE))){
      x <- sample(pool, sum(sizes), replace=TRUE)
      check_common_chunks(x, sizes, counts)
    }
    # Equal-sized, repeated vectors exercise successful non-scalar comparisons.
    sizes <- rep(3L, sum(counts))
    check_common_chunks(rep(c(1, NA, 3), sum(counts)), sizes, counts)
  }
})

test_that("common and varied output retain their layout and column types", {
  built <- data.table::data.table(
    group=rep(c(1L, 2L), each=8),
    panel=rep(c("a", "b"), each=4, times=2),
    selected=rep(c("one", "two"), each=2, times=4),
    x=rep(c(1L, 2L), 8), y=rep(c(3, 4), 8),
    label=factor(rep(c("left", "right"), 8)),
    fill=rep(c("red", "blue"), each=2, times=4))
  result <- animint2:::getCommonChunk(
    data.table::copy(built), c("panel", "selected"), list(group="group"))
  expect_equal(as.data.frame(result$common), data.frame(
    group=c(1L, 1L, 2L, 2L), label=rep(c("left", "right"), 2),
    x=rep(c(1L, 2L), 2), y=rep(c(3, 4), 2)))
  expect_named(result$varied, c("a", "b"))
  expect_named(result$varied$a, c("one", "two"))
  expect_named(result$varied$a$one, c("group", "fill"))
  expect_true(all(result$varied$a$one$fill == "red"))
  expect_true(all(result$varied$b$two$fill == "blue"))
  expect_null(animint2:::getCommonChunk(built, character(), list()))
  expect_null(animint2:::getCommonChunk(built[panel == "a" & selected == "one"],
                                      c("panel", "selected"), list()))
})

test_that("invalid native dimensions fail before indexing", {
  compare <- animint2:::common_chunks_cpp
  expect_error(compare(1:2, 0L, 1L), "invalid chunk size")
  expect_error(compare(1:2, NA_integer_, 1L), "invalid chunk size")
  expect_error(compare(1:2, 2L, 0L), "invalid chunk count")
  expect_error(compare(1:2, 2L, NA_integer_), "invalid chunk count")
  expect_error(compare(1:2, 1L, 1L), "dimensions")
  expect_error(compare(1:2, 2L, 2L), "dimensions")
  expect_error(compare("a", 1L, 1L), "unsupported")
})

test_that("mixed columns and irregular groups match the R reference end to end", {
  reference <- animint2:::getCommonChunk
  reference.env <- new.env(parent=environment(reference))
  reference.env$common_chunks_cpp <- common_chunks_reference
  environment(reference) <- reference.env
  set.seed(258)
  for(i in seq_len(20)){
    built <- data.table::data.table(
      group=rep(c(NA_integer_, 4L, 9L), each=12),
      selected=rep(rep(c("a", "b", "c"), each=4), 3),
      x=rep(c(1, 2, 3, 4), 9),
      y=rep(c(4L, 3L, 2L, 1L), 9),
      flag=sample(c(TRUE, FALSE, NA), 36, replace=TRUE),
      label=factor(rep(c("a", "b", "c", "d"), 9)),
      day=as.Date("2020-01-01") + rep(1:4, 9),
      na_group=0L, row_in_group=rep(1:4, 9))
    if(i %% 2 == 0) built[sample(.N, 3), x := NA_real_]
    if(i %% 3 == 0) built <- built[-sample(nrow(built), 3)]
    built <- built[sample(nrow(built))]
    actual <- animint2:::getCommonChunk(data.table::copy(built), "selected", list())
    expected <- reference(data.table::copy(built), "selected", list())
    expect_equal(actual, expected)
  }
})

test_that("native comparisons do not consume random numbers", {
  set.seed(258)
  before <- .Random.seed
  animint2:::common_chunks_cpp(c(1, 2, 1, 2), c(2L, 2L), 2L)
  expect_identical(.Random.seed, before)
})
