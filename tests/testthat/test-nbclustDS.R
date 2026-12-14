
test_that("nbclustDS errors", {
  
  # Creating differing test data.frames -  preparation
  col1 <- c(16,10,14,2,4,2,1,3,-6,9)
  col2 <- c(3,29,23,15,-8,10,14,2,4,2)
  col3 <- c(-1,17,49,39,14,29,23,15,-8,-9)
  col4 <- c(1,1,1,0,1,0,0,0,1,1)
  
  test_df1 <- data.frame(col1, col2, col3, col4)
  
  # Creating results of nbclustDS to compare to
  nmbr_clust1 <- nbclustDS(df.name = "test_df1", diss = NULL, distance = "euclidean", min.nc = 2, max.nc = 5, method = "ward.D2", index = "all", alphaBeale = 0.1, seed = 123)

  set.seed(123)
  res_expect1 <- NbClust::NbClust(data = test_df1, diss = NULL, distance = "euclidean", min.nc = 2, max.nc = 5, method = "ward.D2", index = "all", alphaBeale = 0.1)


  # Actual Test Start
  expect_named(nmbr_clust1, c("All.index", "All.CriticalValues", "Best.nc"))
  expect_equal(nmbr_clust1$All.index, res_expect1$All.index)
  expect_equal(nmbr_clust1$All.CriticalValues, res_expect1$All.CriticalValues)
  expect_equal(nmbr_clust1$Best.nc, res_expect1$Best.nc)

})

test_that("nbclustDS does not return the cluster number of the individuals", {

  test_df1 <- data.frame(col1 = c(16,10,14,2,4,2,1,3,-6,9),
                         col2 = c(3,29,23,15,-8,10,14,2,4,2),
                         col3 = c(-1,17,49,39,14,29,23,15,-8,-9))

  # NbClust itself returns one cluster number per row
  set.seed(123)
  full <- NbClust::NbClust(data = test_df1, distance = "euclidean", min.nc = 2, max.nc = 5, method = "kmeans", index = "silhouette")
  expect_length(full$Best.partition, nrow(test_df1))

  for (index in c("silhouette", "ch", "kl")){

    res <- nbclustDS(df.name = "test_df1", diss = NULL, distance = "euclidean", min.nc = 2, max.nc = 5, method = "kmeans", index = index, alphaBeale = 0.1, seed = 123)

    expect_false("Best.partition" %in% names(res))
    expect_true(all(c("All.index", "Best.nc") %in% names(res)))

    # nothing in the result has one value per individual
    expect_false(any(vapply(res, function(x){length(x) == nrow(test_df1) && is.null(dim(x))}, logical(1))))

  }

  # the suggested number of clusters is still there
  silhouette <- nbclustDS(df.name = "test_df1", diss = NULL, distance = "euclidean", min.nc = 2, max.nc = 5, method = "kmeans", index = "silhouette", alphaBeale = 0.1, seed = 123)
  expect_equal(silhouette$Best.nc, full$Best.nc)

})

test_that("nbclustDS takes the dissimilarity structure by its name", {

  col1 <- c(16,10,14,2,4,2,1,3,-6,9)
  col2 <- c(3,29,23,15,-8,10,14,2,4,2)
  col3 <- c(-1,17,49,39,14,29,23,15,-8,-9)
  col4 <- c(1,1,1,0,1,0,0,0,1,1)

  test_df1 <- data.frame(col1, col2, col3, col4)
  diss1 <- distDS(df.name = "test_df1", method = "euclidean")

  with_diss <- nbclustDS(df.name = "test_df1", diss = "diss1", distance = NULL, min.nc = 2, max.nc = 5, method = "ward.D2", index = "silhouette", alphaBeale = 0.1, seed = 123)
  with_distance <- nbclustDS(df.name = "test_df1", diss = NULL, distance = "euclidean", min.nc = 2, max.nc = 5, method = "ward.D2", index = "silhouette", alphaBeale = 0.1, seed = 123)

  # the euclidean dissimilarity given by name leads to the same result as the euclidean distance method
  expect_equal(with_diss$Best.nc, with_distance$Best.nc)
  expect_equal(with_diss$All.index, with_distance$All.index)

})

test_that("nbclustDS refuses objects of the wrong type", {

  test_df1 <- data.frame(col1 = c(16,10,14,2,4,2,1,3,-6,9), col2 = c(3,29,23,15,-8,10,14,2,4,2))
  vec1 <- c(16,10,14,2,4)

  expect_error(nbclustDS(df.name = "vec1", diss = NULL, distance = "euclidean", min.nc = 2, max.nc = 5, method = "ward.D2", index = "silhouette", alphaBeale = 0.1, seed = 123),
               "must be of type data.frame or matrix", fixed = TRUE)
  expect_error(nbclustDS(df.name = "test_df1", diss = "test_df1", distance = NULL, min.nc = 2, max.nc = 5, method = "ward.D2", index = "silhouette", alphaBeale = 0.1, seed = 123),
               "The server-side object 'test_df1' must be of type dist, but is of type data.frame.", fixed = TRUE)

})
