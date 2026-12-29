# `LinkOrgs`: An R package for linking records on organizations using half-a-billion open-collaborated records from LinkedIn

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

[**What is LinkOrgs?**](#what-is-linkOrgs)
| [**Installation**](#installation)
| [**Tutorial**](#tutorial)
| [**Comparison with Ground Truth**](#comparison-of-results-with-ground-truth)
| [**References**](#references)
| [**Documentation**](https://github.com/cjerzak/LinkOrgs-software/blob/master/LinkOrgs.pdf)

[<img src="https://img.shields.io/badge/Demo-View%20Demo-blue" alt="Demo Button">](https://connorjerzak.com/wp-content/uploads/2025/01/MainVignette.html)

[![Hugging Face
Dataset](https://img.shields.io/badge/Hugging%20Face-View%20Dataset-orange?style=flat-square&logo=huggingface&logoColor=white)](https://huggingface.co/datasets/cjerzak/LinkOrgs)

[![Hugging Face Space](https://img.shields.io/badge/%F0%9F%A4%96_Hugging%20Face-Launch%20Online%20App-purple?style=for-the-badge&logo=huggingface&logoColor=white)](https://huggingface.co/spaces/cjerzak/LinkOrgs_Online/)

**Note:** You can access a point-and-click implementation online [here](https://huggingface.co/spaces/cjerzak/LinkOrgs_Online/).

## What is LinkOrgs?

LinkOrgs is an R package for organizational record linkage that leverages half-a-billion open-collaborated records from LinkedIn. It provides multiple matching algorithms optimized for different use cases:

| Algorithm | Internet Required | ML-backend Required | Speed | Best For |
|-----------|------------------|---------------------|-------|----------|
| `fuzzy` | No | No | Fast | Simple name matching |
| `bipartite` | Yes | No | Medium | Network-informed matching best for organizations having LinkedIn presence, ~2017 |
| `markov` | Yes | No | Medium | Network-informed matching best for organizations having LinkedIn presence, ~2017 |
| `ml` | Yes | Yes | Slower | High-accuracy semantic matching |
| `transfer` | Yes | No, but requires the `text` package | Slower | Text-model transfer representation approach |

- **Fuzzy matching** (`algorithm="fuzzy"`): Fast parallelized string distance matching using Jaccard, Jaro-Winkler, or other string distances
- **Network-based** (`algorithm="bipartite"` or `"markov"`): Uses LinkedIn's organizational network structure for improved accuracy
- **Machine learning** (`algorithm="ml"`): Transformer-based embeddings (requires JAX backend setup via `BuildBackend()`)
- **Combined** (`algorithm="markov"` + `DistanceMeasure="ml"`): Network + ML hybrid approach
- **Transfer** (`algorithm="transfer"`): Uses transfer-learning text representations without the LinkedIn network stage

## Installation
The most recent version of `LinkOrgs` can be installed directly from the repository using the `devtools` package

```
# install package 
devtools::install_github("cjerzak/LinkOrgs-software/LinkOrgs")
```

The machine-learning based algorithm accessible via the `algorithm="ml"` option relies on `jax`. The network-based linkage approaches (`algorithm="bipartite"` and `algorithm = "markov"`) do not require these packages. To setup the machine learning backend, you can call 

```
# install ML backend  
LinkOrgs::BuildBackend(conda = "auto")
```

Note that ML, transfer, and network options require Internet access on first use to download saved model parameters or LinkedIn-based network information. Downloaded artifacts are cached in a user-writable directory; set `LINKORGS_CACHE_DIR` to override the cache location.

## Quick Start

```r
library(LinkOrgs)

# Sample data
x <- data.frame(org = c("Apple Inc", "Microsoft Corp"))
y <- data.frame(org = c("Apple", "Microsoft Corporation"))

# Link organizations using fuzzy matching
result <- LinkOrgs(x = x, y = y, by.x = "org", by.y = "org",
                   algorithm = "fuzzy", MaxDist = 0.6)
print(result)
```

Read `org` and `org.y` side by side to see the two original names. A
matching pair of input rows appears once. Repeated names keep their
associated observations, including multiple years in a panel. Overlapping
non-key columns receive `.x` and `.y` suffixes.

### Using distances in 0.02

* `MaxDist` is inclusive. Setting it explicitly disables the implicit
  calibration target. If you supply both, a non-NULL
  `AveMatchNumberPerAlias` takes priority. The corresponding network
  parameters work the same way.
* Jaccard compares sets of character windows of length `qgram` (default 2).
  Two names shorter than that length have empty sets and distance zero.
  Missing names are excluded. A threshold of 1 admits every defined
  Jaccard distance, which can produce a very large table.
* The default distance for embeddings is the root mean square of the
  coordinate differences. To migrate a previous R cutoff in ordinary
  Euclidean units, use `old_cutoff / sqrt(ncol(embedx))`. The default
  calculation runs in R. To opt into the JAX backend with 64-bit support,
  set `options(LinkOrgs.use_jax = TRUE)`.
* For a network match, `stringdist` gives the direct distance and
  `stringdist2network` gives the best weighted path. Each path uses the
  larger of the two closest admitted links to one community, multiplied
  by `RelThresNetwork` (default 1.5). The lowest available score is
  `minDist`. A missing score is `NA`.

See the [release notes](LinkOrgs/NEWS.md) for other changes.

## Tutorial
After installing the package, let's get some experience with it in an example. 

```
# load in package 
library(LinkOrgs)

# set up synthetic data for the merge 
x_orgnames <- c("apple","oracle","enron inc.","mcdonalds corporation")
y_orgnames <- c("apple corp","oracle inc","enron","mcdonalds")
x <- data.frame("orgnames_x"=x_orgnames)
y <- data.frame("orgnames_y"=y_orgnames)
```
After creating these synthetic datasets, we're now ready to merge them. We can do this in a number of ways. See the paper listed in the reference for information about which may be most useful for your merge task.  

The fuzzy matcher calibrates a threshold with up to 1,000 sampled rows
from each side. Setting `AveMatchNumberPerAlias = A` targets approximately
`A * sqrt(nrow(x) * nrow(y))` direct matches in total, capped at the full
cross product. For 100 rows against 900, `A = 2` targets 600 pairs, an
average of 6 per left row and 2/3 per right row. The averages coincide for
equal input sizes. Sampling, ties and the minimum threshold of `1e-6` can
change the count. Network matching calibrates each side against the
directory separately and can add further pairs.
``` 
# perform merge using (parallelized) fast fuzzy matching
# LinkOrgs::LinkOrgs can be readily used for non-organizational name matches 
# when doing pure parallelized fuzzy matching 
z_linked_fuzzy <- LinkOrgs::LinkOrgs(x  = x,
                        y =  y,
                        by.x = "orgnames_x",
                        by.y = "orgnames_y",
                        algorithm = "fuzzy", 
                        DistanceMeasure = "jaccard", 
                        AveMatchNumberPerAlias = 4)
```
Next, we'll try using some of the LinkedIn-calibrated approaches using `LinkOrgs::LinkOrgs`: 
```
# perform merge using bipartite network approach
z_linked_bipartite <- LinkOrgs(x  = x, 
                     y =  y, 
                     by.x = "orgnames_x", 
                     by.y = "orgnames_y",
                     AveMatchNumberPerAlias = 10,
                     algorithm = "bipartite", 
                     DistanceMeasure = "jaccard")
                     
# perform merge using markov network approach
z_linked_markov <- LinkOrgs(x  = x, 
                     y =  y, 
                     by.x = "orgnames_x", 
                     by.y = "orgnames_y",
                     AveMatchNumberPerAlias = 10,
                     algorithm = "markov", 
                     DistanceMeasure = "jaccard")


# Build backend for ML model (run once before using algorithm="ml")
# LinkOrgs::BuildBackend(conda_env = "LinkOrgs_env", conda = "auto")
# If conda = "auto" fails, specify the path explicitly:
# LinkOrgs::BuildBackend(conda_env = "LinkOrgs_env",
#                        conda = "/path/to/miniforge3/bin/python")
                     
# perform merge using a machine learning approach
z_linked_ml <- LinkOrgs(x  = x, 
                     y =  y, 
                     by.x = "orgnames_x", 
                     by.y = "orgnames_y",
                     AveMatchNumberPerAlias = 10, 
                     algorithm = "ml", ml_version = "v1")
# note: use conda_env parameter to specify a different environment if needed
# note: ML versions v0-v4 are available with varying parameter counts:
# v0 ~9M, v1 ~30M, v2 ~23M, v3 ~31M, v4 ~17M. Default is v1.

# perform merge using combined network + machine learning approach
z_linked_combined <- LinkOrgs(x  = x, 
                     y =  y, 
                     by.x = "orgnames_x", 
                     by.y = "orgnames_y",
                     AveMatchNumberPerAlias = 10, 
                     AveMatchNumberPerAlias_network = 1, 
                     algorithm = "markov",
                     DistanceMeasure = "ml", ml_version = "v1")

  # Perform a merge using the ML approach, exporting name representations only
  # Returns list(embedx = ..., embedy = ...) for manual linkage.
  rep_joint <- LinkOrgs( 
    x = x, y = y,
    by.x = "orgnames_x",
	by.y = "orgnames_y",
    algorithm = "ml",
    ExportEmbeddingsOnly = TRUE
  )
  
  # returns list(embedx = ...)
  rep_x <- LinkOrgs( 
    x = x, y = NULL,
    by.x = "orgnames_x",
    algorithm = "ml",
    ExportEmbeddingsOnly = TRUE
  ) 
  
  # returns list(embedy = ...)
  rep_y <- LinkOrgs( 
    x = NULL, y = y,
    by.y = "orgnames_y",
    algorithm = "ml",
    ExportEmbeddingsOnly = TRUE) 
```

## Comparison of Results with Ground Truth 
Using the package, we can also assess performance against a ground-truth merged dataset (if available): 
``` 
# (After running the above code)
z_true <- data.frame("orgnames_x"=x_orgnames, "orgnames_y"=y_orgnames)

# Get performance matrix 
PerformanceMatrix <- AssessMatchPerformance(x  = x, 
                                            y =  y, 
                                            by.x = "orgnames_x", 
                                            by.y = "orgnames_y", 
                                            z = z_linked_fuzzy, 
                                            z_true = z_true)
```

## Performance

<a href="https://doi.org/10.1017/psrm.2024.55#gh-light-mode-only">
  <img src="https://i0.wp.com/connorjerzak.com/wp-content/uploads/2025/12/linkorgs1_light.webp#gh-light-mode-only" alt="Figure 1 – light" width="400" height="400">
</a>

<a href="https://doi.org/10.1017/psrm.2024.55#gh-dark-mode-only">
  <img src="https://i0.wp.com/connorjerzak.com/wp-content/uploads/2025/12/linkorgs1_dark.webp#gh-dark-mode-only" alt="Figure 1 – dark" width="400" height="400">
</a>

<a href="https://doi.org/10.1017/psrm.2024.55#gh-light-mode-only">
  <img src="https://i0.wp.com/connorjerzak.com/wp-content/uploads/2025/12/linkorgs2_light.webp#gh-light-mode-only" alt="Figure 2 – light" width="900" height="300">
</a>

<a href="https://doi.org/10.1017/psrm.2024.55#gh-dark-mode-only">
  <img src="https://i0.wp.com/connorjerzak.com/wp-content/uploads/2025/12/linkorgs2_dark.webp#gh-dark-mode-only" alt="Figure 2 – dark" width="900" height="300">
</a>

## Improvements & Future Development Plan
We're always looking to improve the software in terms of ease-of-use and its capabilities. If you have any suggestions/feedback, or need further assistance in getting the package working for your analysis, please email <connor.jerzak@gmail.com>. 

In future releases, we will be expanding the merge capabilities (currently, we only allow inner joins [equivalent to setting `all = F` in the `merge` function from base `R`]; future releases will allow more complex inner, left, right, and outer joins).

## Acknowledgments
We thank [Beniamino Green](https://beniamino.org/about/), [Kosuke Imai](https://imai.fas.harvard.edu/),
[Gary King](https://garyking.org/), [Xiang Zhou](https://scholar.harvard.edu/xzhou/home),  members of the Imai Research Workshop for valuable feedback. We also would like to thank [Gil Tamir](https://www.linkedin.com/in/gil-tamir-4176161b7/) and [Xiaolong Yang](https://xiaolong-yang.com/) for excellent research assistance. 

## License
Creative Commons Attribution-NonCommercial-NoDerivatives 4.0 International (CC BY-NC-ND 4.0).
This package is for academic and non-commercial use only.

## References 

Brian Libgober, Connor T. Jerzak. "Linking Datasets on Organizations Using Half-a-billion Open-collaborated Records." *Political Science Research and Methods*, 2025.
[[PDF]](https://doi.org/10.1017/psrm.2024.55) [[Dataverse]](https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/EHRQQL&faces-redirect=true)
[[Hugging Face]](https://huggingface.co/datasets/cjerzak/LinkOrgs)
```
@article{LibgoberJerzak2025,
	title={Linking datasets on organizations using half a billion open-collaborated records},
	volume={13},
	DOI={10.1017/psrm.2024.55},
	number={4},
	journal={Political Science Research and Methods},
	author={Libgober, Brian and Jerzak, Connor T.},
	year={2025},
	pages={923-942}
}

```

