# dsCluster

Server-side package for cluster analysis in DataSHIELD.

<!-- badges: start -->
[![R-CMD-check](https://github.com/nfdi4health/dsClusterAnalysis/actions/workflows/r-cmd-check.yml/badge.svg)](https://github.com/nfdi4health/dsClusterAnalysis/actions/workflows/r-cmd-check.yml)
[![codecov](https://codecov.io/gh/nfdi4health/dsClusterAnalysis/graph/badge.svg)](https://codecov.io/gh/nfdi4health/dsClusterAnalysis)
<!-- badges: end -->

> **Renamed with release 2.0.0:** the package was called `dsClusterAnalysis` until then (its client `dsClusterAnalysisClient`, now `dsClusterClient`). The function names are unchanged. Release 2.0.0 is a breaking release: the 1.x versions are no longer maintained. The repository keeps its former name until it is renamed, so the links and the install line below still use it.

## About DataSHIELD

DataSHIELD is a software package for non-disclosive federated data analysis using a client - server function architecture. For further information, visit https://www.datashield.org. The most comprehensive packages - dsBaseClient and dsBase - can be found at https://github.com/datashield/dsBaseClient and https://github.com/datashield/dsBase, respectively.
The dsCluster package together with the dsClusterClient package (https://github.com/nfdi4health/dsClusterAnalysisClient) provides additional functionality for DataSHIELD.

## What the package offers

The functions of this package run on the DataSHIELD servers of the studies. Analysts call them through the functions of dsClusterClient, never directly.

| Server-side function | Type | Called by (client) | What it does |
|---|---|---|---|
| `distDS` | assign | `ds.dist` | distance matrix of a data set |
| `hclustDS` | assign | `ds.hclust` | hierarchical clustering of a distance matrix |
| `cutreeDS` | assign | `ds.cutree` | cuts a tree into clusters |
| `kmeansDS` | assign | `ds.kmeans` | k-means clustering |
| `clusterPlotDS` | aggregate | `ds.clusterPlot` | dendrogram of a tree, without labels |
| `nbclustDS` | aggregate | `ds.nbclust` | indices for the number of clusters and the number each index proposes; not the cluster of an individual |
| `varSelLcmSingleDS1` | assign | `ds.varSelLcm` | model-based clustering of mixed data, one study |
| `varSelLcmDS1`, `varSelLcmDS3` | aggregate | `ds.varSelLcm` | model-based clustering across studies: summaries per cluster |
| `varSelLcmDS2`, `varSelLcmDS4` | assign | `ds.varSelLcm` | model-based clustering across studies: the cluster of each observation |

The data sets and other objects are given to the functions by name; a name is only ever looked up, never run as code.

## Installation

The package is installed on the DataSHIELD server (Opal or Armadillo) by its administrator. In R:

```r
install.packages("remotes")
remotes::install_github("nfdi4health/dsClusterAnalysis")
```

For trying the functions without a server, the package also works with [DSLite](https://github.com/datashield/DSLite).

## Help and feedback

Questions, problems and ideas are welcome as [issues](https://github.com/nfdi4health/dsClusterAnalysis/issues).

## Acknowledgements

I am thankful for the help and support of the DataSHIELD Developer Team.

## Contact

Florian.Schwarz@dife.de
