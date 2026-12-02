## colData as a character matrix, one row per patient, as doppelgangR's
## phenoFinder() prepares pData: values are compared exactly and columns
## with no values are dropped
.phenoMatrix <- function(cdata, columns) {
    isVector <- vapply(
        cdata,
        function(v) is.atomic(v) && is.null(dim(v)),
        logical(1L)
    )
    if (is.null(columns)) {
        columns <- names(cdata)[isVector]
    } else {
        if (!is.character(columns) || !length(columns) || anyNA(columns))
            stop("'columns' must be a character vector of colData columns")
        missingCols <- setdiff(columns, names(cdata))
        if (length(missingCols))
            stop(
                "'columns' not found in 'colData(x)': ",
                paste(selectSome(missingCols, 4L), collapse = ", ")
            )
        notVector <- columns[!isVector[columns]]
        if (length(notVector))
            stop(
                "'columns' must be atomic vectors; not: ",
                paste(selectSome(notVector, 4L), collapse = ", ")
            )
        columns <- unique(columns)
    }
    values <- lapply(cdata[columns], as.character)
    values <- Filter(function(v) !all(is.na(v)), values)
    if (length(values) < 2L)
        stop("At least two 'colData' columns with values are needed")
    mat <- do.call(cbind, values)
    dimnames(mat) <- list(rownames(cdata), names(values))
    mat
}

.warnDoppelgangers <- function(res) {
    if (!nrow(res))
        return(invisible(NULL))
    pairs <- paste0(
        res[["primary1"]],
        " <-> ",
        res[["primary2"]],
        " (",
        round(res[["similarity"]], 2),
        ")"
    )
    warning(
        "Possible duplicate patients with near-identical colData (",
        length(pairs),
        "):\n    ",
        paste(selectSome(pairs, 4L), collapse = "\n    "),
        call. = FALSE
    )
}

#' Find patients with near-identical sample metadata
#'
#' Compares every pair of patients in the `colData` of a
#' [MultiAssayExperiment][MultiAssayExperiment::MultiAssayExperiment-class]
#' and flags pairs whose clinical and sample metadata are so similar that
#' they may be the same patient entered twice ("doppelgangers"), using the
#' phenotype similarity of the
#' [doppelgangR](https://bioconductor.org/packages/doppelgangR) package.
#'
#' @details
#' Similarities are computed with [doppelgangR::phenoDist()], as
#' [doppelgangR::doppelgangR()] does for the `pData` of `ExpressionSet`
#' objects. For each pair of patients, only the columns where both have a
#' value are compared. Each column is weighted by `1 - p1 * p2`, where `p1`
#' and `p2` are the frequencies of the two patients' values in that column,
#' so that sharing a rare value (e.g., an exact age in days) counts for more
#' than sharing a common one (e.g., a tumor stage). The similarity is the
#' weighted proportion of matching columns, between 0 and 1. Pairs that
#' share fewer than two columns with values have a similarity of 0.
#'
#' Values are compared exactly, after conversion to character, so numeric
#' values must be identical to match. Columns with no values are dropped.
#' Identifier columns, such as a patient ID that differs for every patient,
#' lower the similarity of every pair equally; the default `minSimilarity`
#' is calibrated with such columns included.
#'
#' The number of comparisons grows with the square of the number of
#' patients; cohorts of a few thousand patients take several minutes.
#' Restricting `columns` makes the check faster.
#'
#' @references
#' Waldron L, Riester M, Ramos M, Parmigiani G, Birrer M (2016). The
#' Doppelgänger Effect: Hidden Duplicates in Databases of Transcriptome
#' Profiles. *Journal of the National Cancer Institute*, 108(11), djw146.
#' \doi{10.1093/jnci/djw146}
#'
#' @param x A
#' [MultiAssayExperiment][MultiAssayExperiment::MultiAssayExperiment-class]
#'
#' @param columns `character()` The names of the `colData` columns to
#' compare. By default, all columns that are atomic vectors.
#'
#' @param minSimilarity `numeric(1)` The similarity, between 0 and 1, at or
#' above which a pair of patients is flagged. The default, `tanh(0.99)`
#' (about 0.757), is the default phenotype threshold of
#' [doppelgangR::doppelgangR()], which applies 0.99 to `atanh(similarity)`.
#'
#' @return A [DataFrame][S4Vectors::DataFrame-class] with one row per
#'   flagged pair of patients, most similar first, and columns:
#' \describe{
#'   \item{primary1, primary2}{The patient identifiers (`colData` row
#'   names)}
#'   \item{similarity}{The phenotype similarity of the pair}
#'   \item{compared}{The number of columns where both patients have a
#'   value}
#' }
#' The columns compared, `minSimilarity`, and the matrix of similarities
#' between all patients are stored in its `metadata`. A warning lists the
#' flagged pairs.
#'
#' @examples
#' data(miniACC, package = "MultiAssayExperiment")
#' ## enter the first patient's metadata a second time, under the ID and
#' ## follow-up time of the second patient
#' cd <- colData(miniACC)
#' cd[2, ] <- cd[1, ]
#' cd$patientID[2] <- rownames(cd)[2]
#' cd$days_to_last_followup[2] <- 1000
#' colData(miniACC) <- cd
#' if (requireNamespace("doppelgangR", quietly = TRUE)) {
#'     res <- checkDoppelgangers(miniACC[, 1:40])
#'     res
#' }
#'
#' @export
checkDoppelgangers <- function(
    x,
    columns = NULL,
    minSimilarity = tanh(0.99)
) {
    if (!is(x, "MultiAssayExperiment"))
        stop("Provide a 'MultiAssayExperiment' object")
    if (
        !isScalarNumber(minSimilarity) ||
            minSimilarity < 0 ||
            minSimilarity > 1
    )
        stop("'minSimilarity' must be a single number between 0 and 1")
    if (!requireNamespace("doppelgangR", quietly = TRUE))
        stop("Install the 'doppelgangR' package to use 'checkDoppelgangers()'")

    mat <- .phenoMatrix(colData(x), columns)
    sim <- 1 - doppelgangR::phenoDist(mat)
    compared <- tcrossprod(!is.na(mat))
    idx <- which(upper.tri(sim) & sim >= minSimilarity, arr.ind = TRUE)
    idx <- idx[order(-sim[idx], idx[, 1L], idx[, 2L]), , drop = FALSE]
    patients <- rownames(mat)
    res <- DataFrame(
        primary1 = patients[idx[, 1L]],
        primary2 = patients[idx[, 2L]],
        similarity = sim[idx],
        compared = as.integer(compared[idx])
    )
    metadata(res) <- list(
        columns = colnames(mat),
        minSimilarity = minSimilarity,
        similarity = sim
    )
    .warnDoppelgangers(res)
    res
}
