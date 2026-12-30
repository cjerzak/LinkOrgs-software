#!/usr/bin/env Rscript
#' LinkOrgs
#'
#' Implements the organizational record linkage algorithms of Libgober and Jerzak (2023+)
#' using half-a-billion open-collaborated records.
#'
#' @param x,y Data frames to be merged.
#' @param by,by.x,by.y Character vector(s) that specify the column names used for merging
#'   data frames `x` and `y`. The merging variables should be organizational names.
#'   See `?base::merge` for more details regarding syntax.
#' @param embedx,embedy Optional pre-computed embedding matrices. If provided, these will
#'   be used instead of computing embeddings from names. Rows correspond to observations
#'   and columns to embedding dimensions. Supply both matrices together.
#'   For network algorithms, the matrices supply direct distances. Directory
#'   matching uses the selected string distance unless `DistanceMeasure = "ml"`.
#'   In that case the matrices must share the coordinate system of the
#'   directory embeddings for `ml_version`. Reading the compressed directory
#'   embeddings with `data.table::fread()` may require the R.utils package.
#' @param embedDistMetric Optional custom distance metric function for embedding-based
#'   matching. It receives one embedding as a column-shaped object and the transposed
#'   candidate embedding matrix, and returns one numeric distance per candidate.
#'   The default is root mean squared coordinate difference (Euclidean distance
#'   divided by the square root of the dimension). See [pDistMatch_euclidean()].
#' @param algorithm Character; specifies which algorithm should be used. Options are
#'   `"fuzzy"`, `"ml"`, `"bipartite"`, `"markov"`, and `"transfer"`. Default is `"ml"`,
#'   which uses a machine-learning approach with Transformer networks and about 30 million
#'   parameters to predict match probabilities using half a billion open-collaborated
#'   records as training data.
#' @param conda_env Character string; specifies a conda environment where JAX and related
#'   packages have been installed (see `?LinkOrgs::BuildBackend`). Used only when
#'   `algorithm='ml'` or `DistanceMeasure='ml'`. Default is `"LinkOrgs_env"`.
#' @param conda_env_required Logical; specifies whether conda environment is required.
#'   Default is `TRUE`.
#' @param ReturnDiagnostics Logical; if `TRUE`, various match-level diagnostics are
#'   returned in the merged data frame. Default is `FALSE`.
#' @param ReturnProgress Logical; if `TRUE`, progress messages are printed during
#'   execution. Default is `TRUE`.
#' @param ToLower Logical; if `TRUE`, converts names to lowercase before matching.
#'   Default is `TRUE`.
#' @param NormalizeSpaces Logical; if `TRUE`, removes extra whitespace from names.
#'   Default is `TRUE`.
#' @param RemovePunctuation Logical; if `TRUE`, removes punctuation from names.
#'   Default is `TRUE`.
#' @param MaxDist Numeric; maximum allowed distance between two matched strings.
#'   Supplying a cutoff disables automatic calibration unless a non-NULL
#'   `AveMatchNumberPerAlias` is also explicitly supplied.
#' @param MaxDist_network Numeric; maximum allowed distance for network-based matching
#'   when using `algorithm = "bipartite"` or `"markov"`. Supplying this cutoff
#'   disables automatic network calibration unless a non-NULL
#'   `AveMatchNumberPerAlias_network` is also explicitly supplied.
#' @param AveMatchNumberPerAlias Target count multiplier `A`. The approximate
#'   total is `A * sqrt(nrow(x) * nrow(y))`, using the geometric mean of the
#'   two row counts. This targets `A` per row on average only for equal sizes.
#'   Default is `10`. Explicit calibration takes priority over `MaxDist`.
#' @param AveMatchNumberPerAlias_network Target count multiplier for each input
#'   versus the directory using the same geometric formula. Default is `2`.
#' @param DistanceMeasure Character; algorithm for computing pairwise string distances.
#'   Options include `"osa"`, `"jaccard"`, `"jw"`, or `"ml"` for embedding-based distance.
#'   See `?stringdist::stringdist` for all string distance options. Default is `"jaccard"`.
#' @param qgram Integer; the q-gram size used in string distance measures. Default is `2`.
#' @param RelThresNetwork Numeric; relative threshold multiplier for network distances.
#'   Default is `1.5`.
#' @param ml_version Character; specifies which version of the ML algorithm to use.
#'   Options are `"v0"` (9M parameters), `"v1"` (30M parameters), `"v2"` (23M
#'   parameters), `"v3"` (31M parameters), and `"v4"` (17M parameters). Default is `"v1"`.
#' @param openBrowser Logical; if `TRUE`, opens browser for debugging. Default is `FALSE`.
#' @param ExportEmbeddingsOnly Logical; if `TRUE` with `algorithm='ml'` (or
#'   `DistanceMeasure='ml'`), returns only ML embeddings for x and/or y without
#'   matching, for offline linkage. Default is `FALSE`.
#' @param ReturnDecomposition Logical; if `TRUE`, returns a list containing the merged
#'   data frame along with intermediate results. Default is `FALSE`.
#' @param python_executable Path to Python executable. If specified, this takes
#'   precedence over `conda_env` for ML/JAX methods.
#' @param nCores Integer; number of CPU cores to use for parallel processing.
#'   Default is `NULL` (auto-detect based on data size).
#' @param deezyLoc Path to DeezyMatch installation (for `algorithm = "deezymatch"`).
#' @param join Which rows to keep. `"inner"` (default) returns only matches.
#'   `"left"` also keeps unmatched rows of `x`, `"right"` keeps unmatched rows
#'   of `y`, and `"full"` keeps unmatched rows of both inputs. This applies
#'   only to the final result (`z`), leaving match evidence and embedding
#'   exports unchanged.
#'
#' @return If `ExportEmbeddingsOnly = TRUE`, returns a list with `embedx` and/or `embedy`
#'   data frames containing the input names and their embeddings. If
#'   `ReturnDecomposition = TRUE`, returns a list with `z` (merged data), `z_RawNames`
#'   (raw name matches), and `z_Network` (network matches). Otherwise, returns the
#'   merged data frame `z`.
#'
#' @details Each matching pair of input rows is returned once. Repeated names
#'   retain all associated records, including repeated years in panel data.
#'   When the keys share a name, the left key keeps its name and the right
#'   key receives a `.y` suffix. Both original values are retained.
#'   Other overlapping columns and input columns that collide with scores
#'   receive `.x` and `.y` suffixes, with numeric suffixes as needed.
#'
#' Outer joins keep the same matches and scores in the same order as an
#' inner join. Unmatched rows follow once each, first from `x` and then
#' from `y`, in input order. The absent side, scores and match diagnostics
#' are `NA`. Use `is.na(z$minDist)` to identify these rows.
#'
#' `LinkOrgs` automatically processes the name text for each dataset
#'   (specified by `by` or `by.x` and `by.y`). Text preprocessing includes:
#'
#' - **Case normalization**: Set `ToLower = FALSE` to preserve case sensitivity.
#' - **Punctuation removal**: Set `RemovePunctuation = FALSE` to preserve punctuation.
#' - **Space normalization**: After punctuation removal, replace each run of
#'   whitespace with one space. Set `NormalizeSpaces = FALSE` to preserve it.
#'
#' All distinct alias-community links participate. For each shared community,
#' combine the closest admitted distance on each side by taking the larger
#' distance and multiplying it by `RelThresNetwork`. The smallest available
#' score across communities and the direct match is returned as `minDist`.
#' The columns `stringdist` and `stringdist2network` give the direct and
#' weighted network distances. An unavailable score is `NA`. With diagnostics,
#' the two component distances for the selected community are unweighted.
#'
#' To use combined machine learning and network methods, set `algorithm` to
#' `"bipartite"` or `"markov"`, and `DistanceMeasure` to `"ml"`.
#'
#' ML and network artifacts are cached in a user-writable directory. Set the
#' `LINKORGS_CACHE_DIR` environment variable to override the default cache path.
#'
#' @examples
#' # Create synthetic data
#' x_orgnames <- c("apple", "oracle", "enron inc.", "mcdonalds corporation")
#' y_orgnames <- c("apple corp", "oracle inc", "enron", "mcdonalds co")
#' x <- data.frame("orgnames_x" = x_orgnames)
#' y <- data.frame("orgnames_y" = y_orgnames)
#'
#' # Perform merge with fuzzy matching
#' linkedOrgs <- LinkOrgs(x = x,
#'                        y = y,
#'                        by.x = "orgnames_x",
#'                        by.y = "orgnames_y",
#'                        algorithm = "fuzzy",
#'                        MaxDist = 0.6)
#'
#' print(linkedOrgs)
#'
#' # Keep every row from x, including names with no match in y.
#' panel <- LinkOrgs(x, y, by.x = "orgnames_x", by.y = "orgnames_y",
#'                   algorithm = "fuzzy", MaxDist = 0.5, join = "left")
#' panel[is.na(panel$minDist), ]
#'
#' @importFrom data.table ":="
#' @importFrom stats runif
#' @importFrom utils download.file unzip View
#' @importFrom dplyr %>% distinct group_by mutate n_distinct filter ungroup
#' @import fastmatch
#' @import doParallel
#' @import reticulate
#' @export
#' @md

LinkOrgs <- function(x = NULL, y = NULL, by = NULL, by.x = NULL,by.y = NULL,
                    embedx = NULL, embedy = NULL, embedDistMetric = NULL, 
                    algorithm = "ml",
                    conda_env = "LinkOrgs_env", conda_env_required = T,
                    ReturnDiagnostics = F, ReturnProgress = T,
                    ToLower = T,
                    NormalizeSpaces = T,
                    RemovePunctuation = T,
                    MaxDist = NULL,
                    MaxDist_network = NULL,
                    AveMatchNumberPerAlias = 10,
                    AveMatchNumberPerAlias_network = 2,
                    DistanceMeasure = "jaccard",
                    qgram = 2,
                    RelThresNetwork = 1.5,
                    ml_version = "v1",
                    openBrowser = F,
                    ExportEmbeddingsOnly = FALSE,
                    ReturnDecomposition = FALSE,
                    python_executable = NULL, 
                    nCores = NULL, 
                    deezyLoc = NULL,
                    join = "inner"){
  join <- match.arg(join, c("inner", "left", "right", "full"))

  # An explicit cutoff disables only the corresponding implicit default.
  # Callers who pass both controls explicitly retain the documented priority.
  if (!is.null(MaxDist) && missing(AveMatchNumberPerAlias)) AveMatchNumberPerAlias <- NULL
  if (!is.null(MaxDist_network) && missing(AveMatchNumberPerAlias_network))
    AveMatchNumberPerAlias_network <- NULL

  # Packages loaded via NAMESPACE imports
  algorithm <- tolower( as.character( algorithm ) )
  DistanceMeasure <- tolower( as.character( DistanceMeasure ) )
  if(algorithm == "ml"){ DistanceMeasure <- "ml" }
  if(algorithm == "transfer"){ DistanceMeasure <- "transfer" }
  # Long downloads can require a longer timeout. Scope both options to this call.
  saved <- options(LinkOrgs.quiet = !isTRUE(ReturnProgress),
                   timeout = max(60*20, getOption("timeout")))
  on.exit(options(saved), add=TRUE)

  # Allow users to pass only `by`
  if (!is.null(by)) {
    if (is.null(by.x)){ by.x <- by };  if (is.null(by.y)){ by.y <- by }
  }

  # Input validation
  if (!is.data.frame(x) && !is.null(x)) {
    stop("'x' must be a data frame")
  }
  if (!is.data.frame(y) && !is.null(y)) {
    stop("'y' must be a data frame")
  }
  if (!is.null(by.x) && !is.null(x) && !(by.x %in% colnames(x))) {
    stop(sprintf("Column '%s' not found in 'x'. Available columns: %s",
                 by.x, paste(colnames(x), collapse = ", ")))
  }
  if (!is.null(by.y) && !is.null(y) && !(by.y %in% colnames(y))) {
    stop(sprintf("Column '%s' not found in 'y'. Available columns: %s",
                 by.y, paste(colnames(y), collapse = ", ")))
  }
  valid_algorithms <- c("ml", "fuzzy", "bipartite", "markov", "transfer")
  if (!algorithm %in% valid_algorithms) {
    stop(sprintf("Invalid algorithm '%s'. Must be one of: %s",
                 algorithm, paste(valid_algorithms, collapse = ", ")))
  }

  # define fast match
  `%fin%` <- function(x, table) {fmatch(x, table, nomatch = 0L) > 0L}

  # Each matcher starts and stops only the workers it uses.

  if(!(DistanceMeasure %in% c("ml", "transfer")) && !is.null(x) && !is.null(y)){
    if(is.null(nCores)){
      nCores <- ifelse(as.double(nrow(x)) * nrow(y) > 500,
                       yes = max(1L, parallel::detectCores() - 2L, na.rm=TRUE),
                       no = 1L)
    }
    # Respect CRAN check limits (usually 2 cores max during R CMD check)
    chk <- tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_", ""))
    if (nzchar(chk) && chk == "true") {
      nCores <- min(nCores, 2L)
    }
  }

  if (xor(is.null(embedx),is.null(embedy)))
    stop("Supply embedx and embedy together")
  if (!is.null(embedx) && (is.null(x) || is.null(y) ||
      !identical(nrow(embedx), nrow(x)) || !identical(nrow(embedy), nrow(y))))
    stop("Each embedding matrix must have one row per corresponding input row")
  z_Network <- linkedIn_embeddings <- NULL
  DownloadFolder <- LinkOrgsCacheDir()
  if (!is.null(embedx)) {
    pFuzzyMatchFxn_touse <- pFuzzyMatch_euclidean
  } else {
    if(algorithm == "ml" | DistanceMeasure == "ml"){
        if(!is.null(python_executable)){
          reticulate::use_python(python_executable, required = conda_env_required)
        } else if(!is.null(conda_env) && nzchar(conda_env)){
          reticulate::use_condaenv(conda_env, required = conda_env_required)
        }
        if(is.null(ml_version)){ ml_version <- "v4" }
        ModelLoc <- gsub(pattern = "\\.zip",
                         replacement = "",
                         x = (ModelZipLoc <- sprintf('%s/Model_%s.zip',
                                                     DownloadFolder,
                                                     ml_version )))
        WeightsLoc <- sprintf('%s/ModelWeights_%s.eqx', DownloadFolder, ml_version)
        CharIndicatorsLoc <- sprintf('%s/CharIndicatorsLoc.csv', DownloadFolder)
  
        if( !file.exists( ModelZipLoc ) | !file.exists( WeightsLoc) | !file.exists(CharIndicatorsLoc) | !dir.exists(ModelLoc) ){
          if(ml_version == "v0"){
            #ModelURL <- "https://www.dropbox.com/scl/fi/1uz9pmw466kfnwwdrinpz/Archive.zip?rlkey=ia7d0nu8syixav8qlnug8gwpt&dl=0"
            #WeightsURL <- "https://www.dropbox.com/scl/fi/7w0fc4vdw372a4jkkwpfp/ModelWeights_v0.eqx?rlkey=5rjppey7i4ymllne5gitxt80x&dl=0"
            ModelURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/Archive_v0.zip"
            WeightsURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/ModelWeights_v0.eqx"
          }
          if(ml_version == "v1"){
            #ModelURL <- "https://www.dropbox.com/scl/fi/irzduuojtq13opz3hqpan/Analysis.zip?rlkey=i9nye1p3tkew00g50wpdwrx6x&dl=0"
            #WeightsURL <- "https://www.dropbox.com/scl/fi/5klzz36zjyhto4eef3vdi/LinkOrgsBase_29PT9M_2024-02-13_ilast.eqx?rlkey=icirb63feja9nv3kq6t5yow8p&dl=0"
            ModelURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/Analysis_v1.zip"
            WeightsURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/LinkOrgsBase_29PT9M_2024-02-13_ilast.eqx"
          }
          if(ml_version == "v2"){ # 2^8 word, 2^8.75 for alias, 10k iters
            #ModelURL <- "https://www.dropbox.com/scl/fi/3rc7u27k1mszc6j9qehqq/AnalysisR_LinkOrgsBase_22PT9M_2024-02-25.zip?rlkey=qp2qclwpcypb43vq43h3wujzs&dl=0"
            #WeightsURL <- "https://www.dropbox.com/scl/fi/467ccsay1cos3baqiyy0k/LinkOrgsBase_22PT9M_2024-02-25_ilast.eqx?rlkey=5nyc0hovvmfj06srmc43mw2w6&dl=0"
            ModelURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/AnalysisR_LinkOrgsBase_22PT9M_2024-02-25.zip"
            WeightsURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/LinkOrgsBase_22PT9M_2024-02-25_ilast.eqx"
          }
          if(ml_version == "v3"){ # 2^8 word, 2^9 for alias, 7k iters
            #ModelURL <- "https://www.dropbox.com/scl/fi/0lzgl5nyqyuebi94n13gy/AnalysisR_LinkOrgsBase_31PT3M_2024-02-26.zip?rlkey=svcuc8z02fg0hh2tn00s1jn9m&dl=0"
            #WeightsURL <- "https://www.dropbox.com/scl/fi/br8qs5w6nhl1ujgsot4wk/LinkOrgsBase_31PT3M_2024-02-26_ilast.eqx?rlkey=cdc8ao6zfkte4tk0dl0z5pnaw&dl=0"
            ModelURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/AnalysisR_LinkOrgsBase_31PT3M_2024-02-26.zip"
            WeightsURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/LinkOrgsBase_31PT3M_2024-02-26_ilast.eqx"
          }
          if(ml_version == "v4"){ # 2^8 word, 2^9 for alias, 14k iters
            #ModelURL <- "https://www.dropbox.com/scl/fi/2mi3v3e88cao9dzw2mns6/AnalysisR_LinkOrgsBase_17PT3M_2024-02-29.zip?rlkey=85d1xgm24t0u8j3l4wl321i4f&dl=0"
            #WeightsURL <- "https://www.dropbox.com/scl/fi/zr4bziggj3nugrpovkxrm/LinkOrgsBase_17PT3M_2024-02-29_ilast.eqx?rlkey=b6f7i8dhuro62hlszm365vofi&dl=0"
            ModelURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/AnalysisR_LinkOrgsBase_17PT3M_2024-02-29.zip"
            WeightsURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/LinkOrgsBase_17PT3M_2024-02-29_ilast.eqx"
          }
  
          # process URLs if using dropbox URLs
          #ModelURL <- dropboxURL2downloadURL(ModelURL);WeightsURL <- dropboxURL2downloadURL(WeightsURL)
  
          # download weights
          if(!file.exists(WeightsLoc)){
            LinkOrgsDownload(WeightsURL, destfile = WeightsLoc, quiet = !isTRUE(ReturnProgress))
          }
  
          # download and unzip model
          if(!file.exists(ModelZipLoc)){
            LinkOrgsDownload(ModelURL, destfile = ModelZipLoc, quiet = !isTRUE(ReturnProgress))
          }
          if(!dir.exists(ModelLoc)){
            unzip(ModelZipLoc, exdir = ModelLoc)
          }
  
          # download characters & save
          #charIndicators <- LinkOrgs::url2dt("https://www.dropbox.com/scl/fi/1jh8nrwsucfzj2gy9rydy/charIndicators.csv.zip?rlkey=wkhqk9x3550l364xbvnvnkoem&dl=0")
          if(!file.exists(CharIndicatorsLoc)){
            charIndicators <- LinkOrgs::url2dt("https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/charIndicators.csv.zip")
            data.table::fwrite(charIndicators, file = CharIndicatorsLoc)
          }
        }
  
        # build model
        print2("Re-building ML model...")
        trainModel <- F; AnalysisName <- "LinkOrgs"
        charIndicators <- as.matrix(data.table::fread(file = CharIndicatorsLoc))
        
        print2("Loading LinkOrgs_Helpers.R...")
        source( sprintf('%s/Analysis/LinkOrgs_Helpers.R', ModelLoc), local = T )
        
        print2("Loading JaxTransformer_Imports.R...")
        source( sprintf('%s/Analysis/JaxTransformer_Imports.R', ModelLoc), local = T )
        
        print2("Loading JaxTransformer_BuildML.R...")
        source( sprintf('%s/Analysis/JaxTransformer_BuildML.R', ModelLoc), local = T )
        
        print2("Loading JaxTransformer_TrainDefine.R...")
        source( sprintf('%s/Analysis/JaxTransformer_TrainDefine.R', ModelLoc), local = T )
        if(isTRUE(ReturnProgress)){ print(sprintf( "Default device backend: %s", jax$default_backend())) }
        
        # obtain trained weights
        print2("Applying trained weights...")
        ModelList <- eq$tree_deserialise_leaves( WeightsLoc, list(ModelList, StateList, opt_state) )
        StateList <- ModelList[[2]]; ModelList <- ModelList[[1]]

        print2(sprintf("Matching via name representations from ML models [%s]...", ml_version))
        
        # Compute embeddings only for the datasets that are present
        embedx <- NULL
        embedy <- NULL
        if (!is.null(x) && !is.null(by.x)) {
          embedx <- NA2ColMean(
            GetAliasRep_BigBatch(
              gsub(pattern = "\\s+", replacement = " ", x = tolower(x[[by.x]])),
              nBatch_BigBatch = 50
            ) )
        }
        if (!is.null(y) && !is.null(by.y)) {
          embedy <- NA2ColMean(
            GetAliasRep_BigBatch(
              gsub(pattern = "\\s+", replacement = " ", x = tolower(y[[by.y]])),
              nBatch_BigBatch = 50
            ) )
        }
        
        pFuzzyMatchFxn_touse <- pFuzzyMatch_euclidean
        
        # NEW: if the user only wants embeddings, return them now
        if (isTRUE(ExportEmbeddingsOnly)) {
          out <- list()
          if (!is.null(embedx)) {
            ex <- data.frame(x[[by.x]], embedx, check.names = FALSE)
            colnames(ex)[1] <- by.x
            out$embedx <- ex     # rows aligned to x input
          }
          if (!is.null(embedy)) {
            ey <- data.frame(y[[by.y]], embedy, check.names = FALSE)
            colnames(ey)[1] <- by.y
            out$embedy <- ey     # rows aligned to y input
          }
          return(out)
        }
        
    }
    if(algorithm == "deezymatch"){
      reticulate::use_condaenv("py39deezy")
      DeezyMatch <- import("DeezyMatch")
      pd <- import("pandas")
      torch <- import("torch")
      np <- import("numpy")
      jax <- import("jax")
      jnp <- import("jax.numpy")
      pickle <- import("pickle")
  
      orig_wd <- getwd()
      setwd( deezyLoc )
      for(val_ in c("x","y")){
        DatasetPath <- c( "./dataset/dataset-candidates_LINKORGS.txt")
        input_ <- eval(parse(text =
                  sprintf('enc2utf8(gsub(pattern = "\\\\s+",
                                  replacement = " ",
                                  x = tolower(%s[[by.%s]])))', # [ir_]
                          val_, val_)))
        tmp <- strsplit(input_,split="")
        input_ <- sapply(1:length(input_), function(s_){
            # append to input with no letters to avoid problems in DeezyMatch
            if(!any(letters %in% tmp[[s_]])){
              input_[s_] <- paste0(input_[s_], " - inc")
            }
            input_[s_]
        } )
        writeLines(input_, con = DatasetPath)
        file.remove( sprintf("./candidates/test2/embeddings/%s",
                            list.files("./candidates/test2/embeddings")) )
        DeezyMatch$inference(input_file_path="./inputs/input_dfm.yaml",
                           dataset_path = DatasetPath,
                           pretrained_model_path="./models/test001/test001.model",
                           pretrained_vocab_path="./models/test001/test001.vocab",
                           inference_mode="vect",
                           scenario="./candidates/test2")
        nBatches <- length(list.files("./candidates/test2/embeddings/")) / 3
        embed <- sapply(0L:(nBatches-1L),function(b_){
          list(cbind(
                np$array( torch$load(sprintf("./candidates/test2/embeddings/rnn_indxs_%s",b_)) ),
                np$array( torch$load(sprintf("./candidates/test2/embeddings/rnn_fwd_%s",b_)) ),
                np$array( torch$load(sprintf("./candidates/test2/embeddings/rnn_bwd_%s",b_)) ) ))
          })
        embed <- (embed <- do.call(rbind,embed))[embed[,1]+1,-1]
  
        if(val_ == "x"){ embedx <- embed }
        if(val_ == "y"){ embedy <- embed }; rm(embed)
        file.remove( sprintf("./candidates/test2/embeddings/%s",
                             list.files("./candidates/test2/embeddings")) )
      }
  
      setwd( orig_wd )
      pFuzzyMatchFxn_touse <- pFuzzyMatch_euclidean
      if(nrow(embedx) != nrow(x)){stop("DeezyMatch output mismatch!")}
      if(nrow(embedy) != nrow(y)){stop("DeezyMatch output mismatch!")}
    }
    if(algorithm == "lookup"){
      # load lookup data - new way 
      {
        # process URLs
        #lookupURL <- dropboxURL2downloadURL("https://www.dropbox.com/scl/fi/ct2qvgrr8jjh6959olrcg/linkedIn_rawData.Rdata?rlkey=v58cqpcccuksie8utobis4eov&dl=0")
        lookupURL <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/linkedIn_rawData.Rdata"
        
        # download
        lookupDest <- sprintf("%s/linkedIn_rawData.Rdata", DownloadFolder)
        if(!file.exists(lookupDest)){
          LinkOrgsDownload(lookupURL, destfile = lookupDest, quiet = !isTRUE(ReturnProgress))
        }
        load( lookupDest )
      }
      
      directory_red <- my_data; rm(my_data)
      directory_red$raw_names <- directory_red[,1]
      directory_red[,1] <- tolower(directory_red[,1])
      colnames(directory_red)[1:3] <- c("alias_name","canonical_id","weights") #colnames(directory)[1:3] <- c("from","to","weights")
  
      # define matching metric
      pFuzzyMatchFxn_touse <- pFuzzyMatch_discrete; DistanceMeasure <- "jaccard"
    }
    if(algorithm == "transfer" | DistanceMeasure == "transfer"){
      TransferModelLoc <- sprintf("%s/TransferLCoefs_tokenizer_parallelism_FALSE_model_bert-base-multilingual-uncased_layers_-1_device_cpu_logging_level_error_FullTRUE.csv", DownloadFolder)
      if( !file.exists(TransferModelLoc) ){
        #transferCoefs_url <- "https://www.dropbox.com/s/b2lvc4illml68w5/TransferLCoefs_tokenizer_parallelism_FALSE_model_bert-base-multilingual-uncased_layers_-1_device_cpu_logging_level_error_FullTRUE.csv.zip?dl=0"
        transferCoefs_url <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main/TransferLCoefs_tokenizer_parallelism_FALSE_model_bert-base-multilingual-uncased_layers_-1_device_cpu_logging_level_error_FullTRUE.csv.zip"
        transferCoefs <- try(t(as.matrix(url2dt( transferCoefs_url )[-1,2])),T)
        data.table::fwrite(transferCoefs, file = TransferModelLoc )
      }
  
      # load in transfer learning coefficients
      transferCoefs <- data.table::fread( TransferModelLoc )
  
      # build transfer learning platform
      if (!requireNamespace("text", quietly = TRUE)) {
        stop("Package 'text' is required for transfer learning. Please install it.")
      }
      try(text::textrpp_initialize(), TRUE)
      BuildTransferText <- gsub(pattern = "function \\(\\)",
                               replacement = "",
                               x = deparse1(BuildTransfer, collapse = "\n"))
      eval(parse(text = BuildTransferText))
  
      print2("Matching via name representations from a LLM...")
      py_gc <- reticulate::import("gc")
      embedx <- getRepresentation_transfer( x[[by.x]] ); gc(); py_gc$collect()
      embedy <- getRepresentation_transfer( y[[by.y]] ); gc(); py_gc$collect()
      if( algorithm == "transfer" | DistanceMeasure == "transfer" ){ pFuzzyMatchFxn_touse <- pFuzzyMatch_euclidean }
    }
  
  }

  # Direct matching and directory matching can use different inputs. A
  # caller may supply direct embeddings and still link by directory names.
  if (is.null(embedx)) pFuzzyMatchFxn_touse <- pFuzzyMatch_discrete
  if (algorithm %in% c("bipartite", "markov")) {
    base_url <- "https://huggingface.co/datasets/cjerzak/LinkOrgs_PackageSupport/resolve/main"
    subdir <- LinkOrgsNetworkSubdir(algorithm)
    location <- LinkOrgsNetworkDirectory(algorithm, sprintf("%s/%s.zip",base_url,subdir),
                                         cache_dir=DownloadFolder, quiet=!isTRUE(ReturnProgress))
    stored <- new.env(parent=emptyenv())
    load(file.path(location,subdir,sprintf("LinkIt_directory_%s.Rdata",algorithm)), envir=stored)
    directory <- data.table::as.data.table(stored$directory)
    print2(sprintf("Directory size: %i aliases",nrow(directory)))
    network_match <- pFuzzyMatch_discrete
    if (DistanceMeasure == "ml") {
      network_match <- pFuzzyMatch_euclidean
      file <- sprintf("Directory_LinkIt_%s_Embeddings_%s.csv.gz",algorithm,ml_version)
      path <- file.path(DownloadFolder,file)
      if (!file.exists(path)) {
        if (!ml_version %in% c("v0","v1"))
          stop("No directory embeddings configured for this ml_version")
        LinkOrgsDownload(sprintf("%s/%s",base_url,file),destfile=path,quiet=!isTRUE(ReturnProgress))
      }
      # Discard the identifier before matrix coercion. Text identifiers
      # must not turn every numeric coordinate into a string.
      coords <- data.table::fread(path,drop=1L,showProgress=isTRUE(ReturnProgress))
      if (nrow(coords) != nrow(directory))
        stop("Expected one directory embedding for each of the original directory rows")
      linkedIn_embeddings <- NA2ColMean(as.matrix(coords))
    }
  }

  # Keep arbitrary user columns out of internal matching and joins.
  original_x <- as.data.frame(x)
  original_y <- as.data.frame(y)
  shared_key <- if (identical(by.x,by.y)) by.x else NULL
  x <- data.table(Xref__ID=seq_len(nrow(x)),KeyX__=x[[by.x]])
  y <- data.table(Yref__ID=seq_len(nrow(y)),KeyY__=y[[by.y]])
  by.x <- "KeyX__"
  by.y <- "KeyY__"

  print2("Pre-processing strings...")
  clean <- function(keys) {
    preprocess_aliases(keys, ToLower, RemovePunctuation, NormalizeSpaces)
  }
  set(x, NULL, by.x, clean(x[[by.x]]))
  set(y, NULL, by.y, clean(y[[by.y]]))
  if (algorithm %in% c("bipartite","markov"))
    directory[["alias_name"]] <- clean(directory[["alias_name"]])

  if (algorithm %in% c("markov","bipartite")) {
    valid <- !is.na(directory$alias_name) & trimws(directory$alias_name) != "" &
             !is.na(directory$canonical_id)
    # Identical normalized names may still have distinct embeddings. Keep
    # all those rows until the minimum for each community is chosen.
    if (DistanceMeasure == "ml") {
      linkedIn_embeddings <- linkedIn_embeddings[valid, , drop=FALSE]
    } else {
      valid <- valid & !duplicated(directory, by=c("alias_name","canonical_id"))
    }
    directory_red <- directory[which(valid), c("alias_name", "canonical_id")]
  }

  print2("Searching for matches in the raw name space...")
  z_RawNames <- as.data.frame( pFuzzyMatchFxn_touse(
                                  x = x, by.x = by.x, embedx = embedx,
                                  y = y, by.y = by.y, embedy = embedy,
                                  embedDistMetric = embedDistMetric,
                                  DistanceMeasure = DistanceMeasure, qgram = qgram, nCores = nCores,
                                  ReturnProgress = ReturnProgress,
                                  MaxDist = MaxDist, AveMatchNumberPerAlias = AveMatchNumberPerAlias))
  # View(z_RawNames[order(z_RawNames$stringdist),c(by.x,by.y,"stringdist")])

  # Score only actual evidence. Keep integer row indices throughout the
  # directory join so a repeated name never stands in for another record.
  pair_cols <- c("Xref__ID", "Yref__ID")
  z <- z_RawNames[c(pair_cols, "stringdist")]
  z$minDist <- z$stringdist
  if (algorithm %in% c("markov", "bipartite")) {
    if (!is.numeric(RelThresNetwork) || length(RelThresNetwork) != 1L ||
        !is.finite(RelThresNetwork) || RelThresNetwork < 0)
      stop("RelThresNetwork must be a single finite nonnegative multiplier")

    directory_links <- function(input, key, embeddings, id, leg) {
      links <- network_match(
        x=input, by.x=key, embedx=embeddings,
        y=directory_red, by.y="alias_name", embedy=linkedIn_embeddings,
        embedDistMetric=embedDistMetric, DistanceMeasure=DistanceMeasure,
        qgram=qgram, nCores=nCores, ReturnProgress=ReturnProgress,
        MaxDist=MaxDist_network, AveMatchNumberPerAlias=AveMatchNumberPerAlias_network)
      # Keep the closest admitted alias per input row and community.
      links <- links[order(links$stringdist,na.last=NA), c(id,"canonical_id","stringdist")]
      links <- links[!duplicated(links[c(id,"canonical_id")]), , drop=FALSE]
      names(links)[3L] <- leg
      links
    }
    left <- directory_links(x,by.x,embedx,"Xref__ID","stringdist.x2network")
    right <- directory_links(y,by.y,embedy,"Yref__ID","stringdist.y2network")
    paths <- merge(left,right,by="canonical_id",sort=FALSE)
    if (nrow(paths)) {
      names(paths)[1L] <- "ID_MATCH"
      paths$stringdist2network <- RelThresNetwork * pmax(paths$stringdist.x2network,
                                                        paths$stringdist.y2network)
      z_Network <- paths
      paths <- paths[order(paths$stringdist2network,paths$ID_MATCH,na.last=NA), , drop=FALSE]
      best <- paths[!duplicated(paths[pair_cols]), , drop=FALSE]
      z <- merge(z,best,by=pair_cols,all=TRUE,sort=FALSE)
      z$minDist <- pmin(z$stringdist,z$stringdist2network,na.rm=TRUE)
    } else {
      z$stringdist2network <- rep(NA_real_,nrow(z))
    }
  }

  render <- function(pairs, how = "inner") {
    if (is.null(pairs)) return(NULL)
    ix <- pairs$Xref__ID
    iy <- pairs$Yref__ID
    fields <- c("stringdist","stringdist2network","minDist")
    if (ReturnDiagnostics || ReturnDecomposition)
      fields <- c(fields,"ID_MATCH","stringdist.x2network","stringdist.y2network")
    scores <- pairs[intersect(fields,names(pairs))]
    if (ReturnDiagnostics) {
      scores$UniversalMatchCol <- x[[by.x]][ix]
      scores$XYref__ID <- if (length(ix)) paste(ix,iy,sep="__LINKED__") else character()
    }
    if (how != "inner") {
      # Only the final result includes unmatched rows. Pad all scores and
      # diagnostics together so an unmatched row never gets a match ID.
      unmatched_x <- if (how %in% c("left", "full")) setdiff(x$Xref__ID, ix) else integer()
      unmatched_y <- if (how %in% c("right", "full")) setdiff(y$Yref__ID, iy) else integer()
      extra <- length(unmatched_x) + length(unmatched_y)
      if (extra > 0L) {
        scores <- scores[c(seq_along(ix), rep.int(NA_integer_, extra)), , drop=FALSE]
        ix <- c(ix, unmatched_x, rep.int(NA_integer_, length(unmatched_y)))
        iy <- c(iy, rep.int(NA_integer_, length(unmatched_x)), unmatched_y)
      }
    }
    bind_match_rows(original_x,original_y,ix,iy,scores,shared_key)
  }
  print2("Returning matched dataset!")
  result <- render(z, join)
  if (ReturnDecomposition)
    return(list(z=result, z_RawNames=render(z_RawNames), z_Network=render(z_Network)))
  result
}
