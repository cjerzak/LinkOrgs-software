# LinkOrgs

[Installation](#installation) · [Quick start](#quick-start) · [Joins](#keeping-unmatched-rows) · [Tutorial](#tutorial) · [Ground truth](#comparison-of-results-with-ground-truth) · [Verification](#verification) · [Manual (PDF)](LinkOrgs.pdf) · [Release notes](LinkOrgs/NEWS.md) · [Citation](#references)

<p>
  <a href="https://connorjerzak.com/wp-content/uploads/2025/01/MainVignette.html"><img src="https://img.shields.io/badge/View%20demo-0969DA?style=flat" height="20" alt="View demo"></a>
  <a href="https://huggingface.co/datasets/cjerzak/LinkOrgs"><img src="https://img.shields.io/badge/View%20dataset-BD5100?style=flat" height="20" alt="View dataset"></a>
  <a href="https://huggingface.co/spaces/cjerzak/LinkOrgs_Online/"><img src="https://img.shields.io/badge/Launch%20app-763AB5?style=flat" height="20" alt="Launch app"></a>
</p>

## What is LinkOrgs?

It’s easy to recognize that “IBM” and “International Business Machines”
refer to the same organization if you’re familiar with the company.
But what if you’re working with thousands of organizations you’ve never
heard of?

LinkOrgs is an R package that helps you link datasets on organizations
by drawing on how people describe their employers across half a billion
LinkedIn records. Its network and machine learning algorithms use this
information to identify potential matches even when organizational names
bear little resemblance to one another.

LinkOrgs also supports conventional fuzzy string matching and is
available through a [point-and-click online app](https://huggingface.co/spaces/cjerzak/LinkOrgs_Online/).

| `algorithm` | How it compares organizations | What you need after installation |
| --- | --- | --- |
| `"fuzzy"` | String distances, including Jaccard and Jaro (`DistanceMeasure = "jw"`) | Works offline |
| `"bipartite"` | Names and shared communities in the bipartite network | Works offline with string distances using the bundled directory |
| `"markov"` | Names and shared communities in the Markov directory | Downloads the directory on first use |
| `"ml"` (default) | Embeddings from a trained LinkOrgs model | [Set up the ML backend](#machine-learning-and-embeddings) and download model files on first use |
| `"transfer"` | Embeddings from a pretrained language model | The `text` package, its backend and model files |

## Installation

Install the R package from the `LinkOrgs` subdirectory of this repository.

```r
# install.packages("devtools")  # If needed
devtools::install_github("cjerzak/LinkOrgs-software", subdir = "LinkOrgs")
```

LinkOrgs caches downloaded files in a user-writable directory. Set the
`LINKORGS_CACHE_DIR` environment variable to choose another location.

## Quick Start

This example runs offline using the default fuzzy distance, Jaccard.
The left table records Apple in two years. The right table has a single
entry for Apple.

```r
library(LinkOrgs)

x <- data.frame(
  org = c("Apple Inc", "Apple Inc", "Microsoft Corp"),
  year = c(2022L, 2023L, 2023L)
)
y <- data.frame(org = c("Apple", "Microsoft Corporation"))

matches <- LinkOrgs(
  x, y, by = "org", algorithm = "fuzzy",
  MaxDist = 0.5, ReturnProgress = FALSE
)
matches[order(matches$year, matches$org), c("year", "org", "org.y", "minDist")]
```

| year | org | org.y | minDist |
| ---: | --- | --- | ---: |
| 2022 | Apple Inc | Apple | 0.5000000 |
| 2023 | Apple Inc | Apple | 0.5000000 |
| 2023 | Microsoft Corp | Microsoft Corporation | 0.3157895 |

**Lower distances indicate closer matches.** Both Apple rows qualify because
`MaxDist` includes the boundary. Each qualifying pair of input rows appears
once, so a single name can match multiple records.
The original names remain in `org` and `org.y`. Other columns that occur in
both inputs get `.x` and `.y` suffixes.

### Keeping unmatched rows

Suppose you want to keep every year in a panel, even when you can’t find
a match for an organization. Put the panel on the left and use
`join = "left"`. The choice of join leaves the matches and scores unchanged.

| `join` | Unmatched rows to keep |
| --- | --- |
| `"inner"` (default) | None |
| `"left"` | Rows from `x` |
| `"right"` | Rows from `y` |
| `"full"` | Rows from both tables |

Add one organization to each of the [quick start](#quick-start) tables
and use a full join to see which names have no match.

```r
panel <- rbind(x, data.frame(org = "Oracle", year = 2023L))
directory <- rbind(y, data.frame(org = "Zoom"))
linked <- LinkOrgs(
  panel, directory, by = "org", algorithm = "fuzzy",
  MaxDist = 0.5, join = "full", ReturnProgress = FALSE
)
linked[is.na(linked$minDist), c("year", "org", "org.y", "minDist")]
```

| year | org | org.y | minDist |
| ---: | --- | --- | ---: |
| 2023 | Oracle | NA | NA |
| NA | NA | Zoom | NA |

The three matches come first. Each unmatched row follows once, in input
order from `x` and then `y`. The other table’s columns, scores and match
diagnostics are `NA` for those rows.

### Choosing a distance cutoff

How selective should you be when matching organizations? That depends in
part on what you’ll do with the results. If you plan to review the pairs
by hand, a more generous cutoff can help you catch matches you might
otherwise miss. If you’ll use the matches directly in an analysis, a
stricter cutoff can reduce the risk of linking unrelated organizations.

If you know roughly how many pairs you can review, you can
[calibrate the cutoff](#calibrate-a-cutoff) to target that number.

* **Fixed cutoffs.** Set `MaxDist` for direct matches and `MaxDist_network`
  for links to a directory. An explicit cutoff disables the corresponding
  default calibration. If you supply both controls, a non-`NULL` calibration
  target takes priority.
* **Short or missing names.** Jaccard compares sets of character windows
  of length `qgram` (default 2). Two one-character names have empty sets
  and distance zero at this default. Missing names are excluded. A cutoff
  of 1 admits every defined Jaccard pair and can produce a large table.
* **Embedding distances.** By default, LinkOrgs uses the root mean square
  of the coordinate differences. To convert a Euclidean cutoff to this
  scale, use `euclidean_cutoff / sqrt(ncol(embedx))`, where `embedx`
  contains only numeric coordinates. For example, a Euclidean cutoff of
  10 in 100 dimensions corresponds to `MaxDist = 1`. R computes distances
  by default. Use `options(LinkOrgs.use_jax = TRUE)` for 64-bit JAX distances.

## Tutorial

### Calibrate a cutoff

Use `by.x` and `by.y` when the column names differ. On these small tables,
the default target of 10 would admit all 16 possible pairs. Setting the
target to 1 gives four direct matches.

```r
library(LinkOrgs)

left <- data.frame(name = c("apple", "oracle", "enron inc.", "mcdonalds corporation"))
right <- data.frame(alias = c("apple corp", "oracle inc", "enron", "mcdonalds"))

calibrated <- LinkOrgs(
  left, right, by.x = "name", by.y = "alias",
  algorithm = "fuzzy", AveMatchNumberPerAlias = 1, ReturnProgress = FALSE
)
calibrated[, c("name", "alias", "minDist")]
```

`AveMatchNumberPerAlias = A` targets roughly `A * sqrt(nrow(x) * nrow(y))`
direct pairs in total, capped at the full cross product. With 100 rows on
one side and 900 on the other, `A = 2` targets 600 pairs. That works out to
6 per left row and 2/3 per right row on average.

Calibration uses all finite distances between samples of up to 1,000 rows
per side. Sampling, tied distances and the minimum cutoff of `1e-6` can
change the count. In the [100 × 900 verification example](verification/REPORT.md#what-changed-in-the-examples),
16 pairs tied at the cutoff and 606 qualified.

### Use network information

Remember “IBM” and “International Business Machines”? The two names
don’t share a single two-character sequence, so their Jaccard distance
is 1. Let’s see what happens when we use the same cutoff as in the
[quick start](#quick-start), first with spelling alone and then with
the bundled network directory.

```r
library(LinkOrgs)

short_name <- data.frame(org = "IBM")
full_name <- data.frame(org = "International Business Machines")

fuzzy <- LinkOrgs(
  short_name, full_name, by = "org", algorithm = "fuzzy",
  MaxDist = 0.5, ReturnProgress = FALSE
)
nrow(fuzzy)

network <- LinkOrgs(
  short_name, full_name, by = "org", algorithm = "bipartite",
  MaxDist = 0.5, MaxDist_network = 0, ReturnProgress = FALSE
)
network[, c("org", "org.y", "stringdist", "stringdist2network", "minDist")]
```

Fuzzy matching returns no rows. The network finds one match because
both names appear in the same group of aliases, or *community*, in the
directory. Each name matches its own directory entry at distance zero.

| org | org.y | stringdist | stringdist2network | minDist |
| --- | --- | ---: | ---: | ---: |
| IBM | International Business Machines | NA | 0 | 0 |

`stringdist` is `NA` here because the direct distance exceeded `MaxDist`.
For each shared community, LinkOrgs finds each name’s closest qualifying
link, then multiplies the larger distance by `RelThresNetwork` (default 1.5).
`stringdist2network` is the lowest of those scores. `minDist` is the
lowest available score across both routes.

To calibrate directory links, use `AveMatchNumberPerAlias_network` in
place of `MaxDist_network`. LinkOrgs calibrates each side against the
directory separately. The network can add pairs beyond the direct target.
To try the other directory, change `"bipartite"` to `"markov"`.

### Machine learning and embeddings

We trained the LinkOrgs model on millions of examples of how people
refer to their employers. The model represents each organizational name
as a list of numbers called an *embedding*. Two names for the same
organization can have similar embeddings even when their spellings
differ substantially.

Run `BuildBackend()` once to set up the JAX model environment. If automatic
detection fails, pass the path to the conda executable, for example
`conda = "/path/to/miniforge3/bin/conda"`. The default environment is
`LinkOrgs_env`. The model versions range from `"v0"` to `"v4"`, with `"v1"`
as the default.

```r
LinkOrgs::BuildBackend(conda = "auto")
```

Use the `left` and `right` tables from [Calibrate a cutoff](#calibrate-a-cutoff)
to match names with the model or export their embeddings.

```r
model_matches <- LinkOrgs(
  left, right, by.x = "name", by.y = "alias",
  algorithm = "ml", ml_version = "v1", AveMatchNumberPerAlias = 1
)

vectors <- LinkOrgs(
  left, right, by.x = "name", by.y = "alias",
  algorithm = "ml", ExportEmbeddingsOnly = TRUE
)
```

`vectors$embedx` and `vectors$embedy` each contain the original names in
the first column and one row of coordinates per input row. You can also
export just one side by omitting the other table and its key. To reuse the
coordinates, remove the name column and preserve the original row order.

```r
reused <- LinkOrgs(
  left, right, by.x = "name", by.y = "alias",
  embedx = as.matrix(vectors$embedx[, -1, drop = FALSE]),
  embedy = as.matrix(vectors$embedy[, -1, drop = FALSE]),
  AveMatchNumberPerAlias = 1
)
```

For network matching with model distances, use `DistanceMeasure = "ml"`.
The package can download directory embeddings for `"v0"` and `"v1"`.
Install `R.utils` to read the compressed directory file.

```r
combined <- LinkOrgs(
  left, right, by.x = "name", by.y = "alias",
  algorithm = "markov", DistanceMeasure = "ml", ml_version = "v1",
  AveMatchNumberPerAlias = 1, AveMatchNumberPerAlias_network = 1
)
```

## Comparison of Results with Ground Truth

For an [outer join](#keeping-unmatched-rows), pass only the matched pairs
to `AssessMatchPerformance()`. Use `linked[!is.na(linked$minDist), , drop = FALSE]`
for `z`. Filtering on `minDist` keeps pairs found only through the network.

Use the [quick start](#quick-start) objects to compare the matches with
two known name pairs.

```r
truth <- data.frame(
  org = c("Apple Inc", "Microsoft Corp"),
  org.y = c("Apple", "Microsoft Corporation")
)
AssessMatchPerformance(x = x, y = y, z = matches, z_true = truth, by = "org")
```

`AssessMatchPerformance()` counts **distinct key pairs**. The two Apple
years give one predicted name pair, so the three matching rows yield two
true positives. The other two possible name pairs are true negatives.
There are no false positives or false negatives in this example.

**An incomplete reference can make correct matches look like errors.**
`AssessMatchPerformance()` counts every predicted pair missing from
`z_true` as a false positive. For example, if you leave the Microsoft
pair out of `truth`, the function reports one false positive even though
the two names refer to the same company.

## Verification

How do we know that LinkOrgs performs its calculations as intended?
We modeled key calculations in Lean, a mathematical proof assistant.
For example, we proved that our model of the Jaccard matcher returns
each qualifying pair of rows exactly once. We then tested the R package
against these models. Whether two names actually refer to the same
organization remains an empirical question.

The [verification report](verification/REPORT.md) describes the
[assumptions](verification/REPORT.md#trust-and-scope) and the checks
against LinkOrgs 0.02. These cover distance calculations, threshold
calibration, assessment counts, how work is divided among processors,
string matching, network scores and row joins.

The [recorded run](verification/evidence/replay.txt) passed all 124 package
tests for that revision. The later outer joins have separate
[R tests](LinkOrgs/tests/testthat/test-row-identity.R) and fall outside
the scope of those proofs.
[Browse the 24 findings and regression tests](verification/FINDINGS.md)
or [reproduce the checks](verification/README.md#reproduce-the-checks).

## Performance

How much does incorporating LinkedIn information improve record linkage?
In our [published study](https://doi.org/10.1017/psrm.2024.55), we linked
lobbying records to stock market data. The LinkedIn-based methods found
more true matches than fuzzy matching across a range of cutoffs.
Combining the bipartite network with machine learning took longer to run
than fuzzy matching and produced the highest F₂ score on this task.
That score gives more weight to missed matches than to false positives.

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

## Feedback and support

For suggestions or help using the package, email
<connor.jerzak@gmail.com>.

## Acknowledgments

We thank [Beniamino Green](https://beniamino.org/about/), [Kosuke Imai](https://imai.fas.harvard.edu/),
[Gary King](https://garyking.org/), [Xiang Zhou](https://scholar.harvard.edu/xzhou/home)
and members of the Imai Research Workshop for valuable feedback. We also thank
[Gil Tamir](https://www.linkedin.com/in/gil-tamir-4176161b7/) and
[Xiaolong Yang](https://xiaolong-yang.com/) for excellent research assistance.

## License
Creative Commons Attribution-NonCommercial-NoDerivatives 4.0 International (CC BY-NC-ND 4.0).
This package is for academic and non-commercial use only.

## References

Brian Libgober, Connor T. Jerzak. "Linking Datasets on Organizations Using Half-a-billion Open-collaborated Records." *Political Science Research and Methods*, 2025.
[[PDF]](https://doi.org/10.1017/psrm.2024.55) [[Dataverse]](https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/EHRQQL&faces-redirect=true)
[[Hugging Face]](https://huggingface.co/datasets/cjerzak/LinkOrgs)
```bibtex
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
