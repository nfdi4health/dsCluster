## [2.0.0](https://github.com/nfdi4health/dsClusterAnalysis/compare/1.0.1...2.0.0) (2026-12-15)

### ⚠ BREAKING CHANGES

* the package is renamed from dsClusterAnalysis to dsCluster. Server administrators install it under the new name; the function names (kmeansDS, hclustDS, nbclustDS, ...) are unchanged. Also changed since 1.0.1: nbclustDS no longer returns Best.partition, the cluster number of every individual (the indices, their critical values and the proposed numbers of clusters are still returned); every object a function receives by name is looked up instead of being run as code, so a missing object or one of the wrong class stops with an error; the pinned versions of dependencies are gone.

### Features

* rename the package to dsCluster ([8cb9e0e](https://github.com/nfdi4health/dsClusterAnalysis/commit/8cb9e0e983455548f74e84ab44c2bf3c8c8e959c))

### Bug Fixes

* nbclustDS no longer returns the cluster number of every individual ([04f3cb3](https://github.com/nfdi4health/dsClusterAnalysis/commit/04f3cb3714af7dfc27aac7b8664a1794d764cadb))
* objects looked up by name, dependencies and tests for a green check ([8e5fb99](https://github.com/nfdi4health/dsClusterAnalysis/commit/8e5fb99a30418b9f7ec6163c51f590520461f50a))
