test_that("kmeansDS clusters the data set given by its name", {

  col1 <- c(16,10,14,2,4,-2,31,49,-1,47)
  col2 <- c(3,29,23,15,-8,50,-1,17,17,47)
  col3 <- c(-1,17,49,39,14,27,12,44,-7,22)
  col4 <- c(1,1,1,0,1,0,1,1,0,1)

  test_df1 <- data.frame(col1, col2, col3, col4)
  test_m1 <- as.matrix(test_df1)

  res1 <- kmeansDS(df.name = "test_df1", clusters = 2, iter.max = 5, nstart = 1, algorithm = "Hartigan-Wong", trace = FALSE, seed = 123)
  res2 <- kmeansDS(df.name = "test_m1", clusters = 2, iter.max = 5, nstart = 1, algorithm = "Hartigan-Wong", trace = FALSE, seed = 123)

  # the same clustering as the native R function with the same seed
  set.seed(123)
  expected <- stats::kmeans(test_df1, 2, 5, 1, "Hartigan-Wong")$cluster

  expect_equal(res1, expected)
  expect_equal(res2, expected, ignore_attr = TRUE)
  expect_length(res1, 10)
  expect_setequal(unique(res1), c(1, 2))

})

test_that("kmeansDS errors", {

  col1 <- c(16,10,14,2,4,-2,31,49,-1,47)
  col2 <- c(3,29,23,15,-8,50,-1,17,17,47)
  col5 <- c(0,9,-4,27,29,2,9,NA,13,30)

  test_df2 <- data.frame(col1, col2, col5)

  expect_error(kmeansDS("test_df2", 2, iter.max = 5, nstart = 1, algorithm = "Hartigan-Wong", trace = FALSE, seed = 123), "The data frames contains NAs.", fixed = TRUE)
  expect_error(kmeansDS("test_df2$col1", 2, iter.max = 5, nstart = 1, algorithm = "Hartigan-Wong", trace = FALSE, seed = 123), "must be of type data.frame or matrix", fixed = TRUE)
  expect_error(kmeansDS("not_there", 2, iter.max = 5, nstart = 1, algorithm = "Hartigan-Wong", trace = FALSE, seed = 123), "The server-side object 'not_there' does not exist.", fixed = TRUE)
  # the data set itself is not accepted, only its name
  expect_error(kmeansDS(test_df2, 2, iter.max = 5, nstart = 1, algorithm = "Hartigan-Wong", trace = FALSE, seed = 123), "single character string", fixed = TRUE)

})
