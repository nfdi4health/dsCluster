# The disclosure settings and the seed setting the server-side functions read,
# as a DataSHIELD server provides them.
source("disclosure/set_disclosure_settings.R")
source("random/set_random_seed_settings.R")

set.standard.disclosure.settings()

# Two well separated groups with two numeric variables and one factor, for the
# model-based clustering tests. `prob` is the share of level 1 in the two groups.
make_cluster_data <- function(seed, n = 40, prob = c(0.3, 0.7)){
  set.seed(seed)
  data.frame(x = c(stats::rnorm(n, 10, 1), stats::rnorm(n, 30, 1)),
             y = c(stats::rnorm(n, 5, 1), stats::rnorm(n, 50, 2)),
             f = factor(c(stats::rbinom(n, 1, prob[1]), stats::rbinom(n, 1, prob[2]))))
}

# The arguments ds.varSelLcm passes to the clustering functions by default.
varsel_defaults <- list(num.clust = 2, vbleSelec = TRUE, crit.varsel = "BIC", initModel = 50,
                        nbcores = 1, nbSmall = 250, iterSmall = 20, nbKeep = 50,
                        iterKeep = 1000, tolKeep = 1e-7)
