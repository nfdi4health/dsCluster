# Runs one of the clustering functions with the default arguments of ds.varSelLcm.
run_varsel <- function(fun, df, ...){
  do.call(fun, c(list(df = df), varsel_defaults, list(...)), envir = parent.frame())
}

test_that("varSelLcmSingleDS1 finds the two groups of one study", {

  D <- make_cluster_data(seed = 1)

  set.seed(1)
  clusters <- run_varsel(varSelLcmSingleDS1, "D")

  expect_length(clusters, nrow(D))
  # every observation of a group is in the same cluster, and the groups are in different ones
  expect_length(unique(clusters[1:40]), 1)
  expect_length(unique(clusters[41:80]), 1)
  expect_false(clusters[1] == clusters[41])

})

test_that("varSelLcmDS1 returns one summary row per cluster", {

  D <- make_cluster_data(seed = 1)

  set.seed(1)
  summary1 <- run_varsel(varSelLcmDS1, "D")

  expect_s3_class(summary1, "data.frame")
  expect_equal(nrow(summary1), 2)
  expect_true(all(c("Mean_X_x", "Mean_X_y", "SD_X_x", "SD_X_y", "Observations", "CAT_X_f_X_0", "CAT_X_f_X_1") %in% colnames(summary1)))
  expect_equal(summary1$Observations, c(40, 40))
  expect_equal(sort(summary1$Mean_X_x), sort(c(mean(D$x[1:40]), mean(D$x[41:80]))))
  expect_equal(sort(summary1$SD_X_y), sort(c(stats::sd(D$y[1:40]), stats::sd(D$y[41:80]))))
  # the level counts of a cluster add up to its observations
  expect_equal(summary1$CAT_X_f_X_0 + summary1$CAT_X_f_X_1, summary1$Observations)

})

test_that("the clustering functions stop when a cell is below the disclosure threshold", {

  # level 1 has two observations in the first group: fewer than nfilter.tab (3)
  D <- make_cluster_data(seed = 1)
  D$f <- factor(c(rep(c(1, 0), c(2, 38)), rep(c(1, 0), c(30, 10))))

  set.seed(1)
  expect_error(run_varsel(varSelLcmDS1, "D"),
               "Initial cluster creation caused one categorical variable to have between 1 and 2 observations in one cluster.", fixed = TRUE)
  set.seed(1)
  expect_error(run_varsel(varSelLcmSingleDS1, "D"),
               "Cluster creation caused one categorical variable to have between 1 and 2 observations in one cluster.", fixed = TRUE)

})

test_that("the clustering functions refuse objects that are no data frame", {

  M <- as.matrix(make_cluster_data(seed = 1)[, c("x", "y")])

  expect_error(run_varsel(varSelLcmDS1, "M"), "must be of type data.frame", fixed = TRUE)
  expect_error(run_varsel(varSelLcmSingleDS1, "M"), "must be of type data.frame", fixed = TRUE)
  expect_error(run_varsel(varSelLcmDS1, "not_there"), "The server-side object 'not_there' does not exist.", fixed = TRUE)
  expect_error(varSelLcmDS3("M"), "must be of type data.frame", fixed = TRUE)

})

test_that("the four steps of ds.varSelLcm work together for two studies", {

  study1 <- make_cluster_data(seed = 1)
  study2 <- make_cluster_data(seed = 2)

  # step 1, in each study
  set.seed(1)
  summary1 <- run_varsel(varSelLcmDS1, "study1")
  set.seed(2)
  summary2 <- run_varsel(varSelLcmDS1, "study2")

  # what the client-side function sends back to every study
  initialRun_char_vect <- paste0(as.character(unlist(list(summary1, summary2))), collapse = ",")
  colnames_char_vect <- paste0(colnames(summary1), collapse = ",")

  # step 2, in study 1: its own summary is recognised and left out
  expect_message(
    cluster_pre <- run_varsel(varSelLcmDS2, "study1", num.iterations = 2,
                              initialRun_char_vect = initialRun_char_vect,
                              colnames_char_vect = colnames_char_vect,
                              entries_per_study = 6),
    "Duplicate Dataset Identified.", fixed = TRUE)

  expect_length(cluster_pre, 2)
  expect_length(cluster_pre[[1]], nrow(study1))
  expect_s4_class(cluster_pre[[2]], "VSLCMresults")
  # the model was fitted on the study's rows plus two rounds of simulated rows of the other study
  expect_equal(length(VarSelLCM::fitted(cluster_pre[[2]])), nrow(study1) + 2 * nrow(study2))

  # step 3, in study 1: reads cluster_pre
  final <- varSelLcmDS3("study1")

  expect_length(final, 7)
  expect_equal(nrow(final[[1]]), 2)
  expect_true(all(c("Mean_X_x", "Mean_X_y", "CAT_X_f_X_0", "CAT_X_f_X_1") %in% colnames(final[[1]])))
  # shares of the factor levels within a cluster
  expect_equal(final[[1]]$CAT_X_f_X_0 + final[[1]]$CAT_X_f_X_1, c(1, 1))
  expect_setequal(names(final[[3]]), c("x", "y", "f"))

  # step 4, in study 1: clusters 1 and 2 are renumbered to 2 and 1
  renumbered <- varSelLcmDS4(num.clust = 2, final_match_char = "1,2,2,1", final_colnames_char = "results_values,Matching")

  expect_length(renumbered, nrow(study1))
  expect_equal(renumbered, 3 - cluster_pre[[1]])

})
