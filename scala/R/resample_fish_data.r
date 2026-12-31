#' Resample Fish Data for Bootstrap Analysis
#'
#' Resamples fish data for bootstrap uncertainty estimation by resampling samples within strata and
#' then the counts of fish within samples.
#'
#' @param fish_data Data frame with fish observation data including columns: stratum, sample_id,
#'   length, male, female, unsexed, total. An optional column cluster_id groups samples that are to be
#'   resampled together, e.g., the samples of each processing grade from one tow.
#'
#' @return Resampled fish data frame with one row for each sample and length class with at least one
#'   fish. Columns other than the counts take the value of the first record of the sample and length.
#'
#' @details
#' The bootstrap is hierarchical:
#' \enumerate{
#'   \item Samples (or clusters of samples, if cluster_id is present) are resampled with replacement
#'     within each stratum.
#'   \item For each sample drawn, the number of fish in each length class is a Poisson variable with
#'     mean equal to the observed number, split among male, female, and unsexed fish in the observed
#'     proportions. This is drawn as independent Poisson variables for each sex.
#' }
#' Each sample drawn is given a new sample_id, so that a sample drawn twice counts twice. The
#' calculations are vectorised over all samples and length classes.
#'
#' @importFrom stats rpois
#' @seealso \code{\link{calculate_length_compositions}} for the main analysis function that uses this resampling,
#'   \code{\link{generate_test_data}} for creating test data to resample
#' @export
resample_fish_data <- function(fish_data) {
  # Validate input
  if (!is.data.frame(fish_data)) {
    stop("fish_data must be a data frame")
  }

  required_cols <- c("stratum", "sample_id", "length", "male", "female", "unsexed")
  missing_cols <- setdiff(required_cols, names(fish_data))
  if (length(missing_cols) > 0) {
    stop("fish_data must contain required columns: ", paste(missing_cols, collapse = ", "))
  }

  if (nrow(fish_data) == 0) {
    stop("fish_data cannot be empty")
  }

  sexes <- c("male", "female", "unsexed")
  if (!"total" %in% names(fish_data)) {
    fish_data$total <- fish_data$male + fish_data$female + fish_data$unsexed
  }
  if (anyNA(fish_data[c(sexes, "total", "length", "sample_id", "stratum")])) {
    stop("fish_data must not contain missing strata, sample identifiers, lengths, or counts")
  }
  clustered <- "cluster_id" %in% names(fish_data)
  cluster <- if (clustered) fish_data$cluster_id else fish_data$sample_id
  if (anyNA(cluster)) {
    stop("cluster_id must not contain missing values")
  }

  # Sum the records of each sample and length class. Rows are ordered by stratum (as they
  # first appear), sample, and length
  stratum_index <- match(fish_data$stratum, unique(fish_data$stratum))
  sample_index <- match(fish_data$sample_id, unique(fish_data$sample_id))
  sorted <- fish_data[order(stratum_index, sample_index, fish_data$length), , drop = FALSE]
  key <- paste(sorted$stratum, sorted$sample_id, sorted$length, sep = "\r")
  group <- match(key, unique(key))
  first <- sorted[!duplicated(group), , drop = FALSE]
  sums <- rowsum(as.matrix(sorted[c(sexes, "total")]), group, reorder = FALSE)

  # Draw samples (or clusters) with replacement within each stratum
  cluster <- if (clustered) first$cluster_id else first$sample_id
  strata <- unique(first$stratum)
  draws <- lapply(strata, function(stratum) {
    rows <- which(first$stratum == stratum)
    units <- split(rows, match(cluster[rows], unique(cluster[rows])))
    drawn <- units[sample.int(length(units), replace = TRUE)]
    row <- unlist(drawn, use.names = FALSE)
    draw <- rep(seq_along(drawn), lengths(drawn))
    sample_id <- paste0(stratum, "_resample_", draw)
    if (clustered) {
      # Samples of the same cluster remain separate samples
      sample_id <- paste0(sample_id, "_", match(first$sample_id[row], unique(first$sample_id)))
    }
    list(row = row, sample_id = sample_id)
  })
  row <- unlist(lapply(draws, `[[`, "row"))
  sample_id <- unlist(lapply(draws, `[[`, "sample_id"))

  # Poisson counts: the total of a length class is split in the observed proportions of sexes
  sex_total <- rowSums(sums[, sexes, drop = FALSE])
  mean_count <- sums[, sexes, drop = FALSE] * ifelse(sex_total > 0, sums[, "total"] / sex_total, 0)
  counts <- matrix(
    as.numeric(stats::rpois(length(row) * length(sexes), mean_count[row, ])),
    ncol = length(sexes), dimnames = list(NULL, sexes)
  )
  total <- rowSums(counts)
  keep <- total > 0
  if (!any(keep)) {
    return(data.frame())
  }

  result <- data.frame(
    stratum = first$stratum[row][keep],
    sample_id = sample_id[keep],
    length = first$length[row][keep],
    counts[keep, , drop = FALSE],
    total = total[keep],
    stringsAsFactors = FALSE
  )
  other <- setdiff(names(first), names(result))
  result[other] <- first[row[keep], other, drop = FALSE]
  rownames(result) <- NULL
  result
}
