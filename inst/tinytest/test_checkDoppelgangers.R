source("helpers.R")

if (!requireNamespace("doppelgangR", quietly = TRUE))
    exit_file("doppelgangR not available")

## a subset of patients keeps the pairwise comparisons fast
mini <- miniACC[, 1:30]
cd <- colData(mini)
patients <- rownames(cd)

## enter the metadata of patient 'from' again for patient 'to', keeping the
## ID of 'to' and changing the columns in 'change'
plantDuplicate <- function(x, from, to, change = list()) {
    cdata <- colData(x)
    cdata[to, ] <- cdata[from, ]
    cdata[to, "patientID"] <- to
    for (col in names(change))
        cdata[to, col] <- change[[col]]
    colData(x) <- cdata
    x
}

## input validation
expect_error(checkDoppelgangers(list()), "MultiAssayExperiment")
expect_error(checkDoppelgangers(mini, minSimilarity = 2), "'minSimilarity'")
expect_error(
    checkDoppelgangers(mini, minSimilarity = c(0.5, 0.9)),
    "'minSimilarity'"
)
expect_error(checkDoppelgangers(mini, columns = 1:3), "'columns'")
expect_error(
    checkDoppelgangers(mini, columns = c("gender", "nope")),
    "not found.*nope"
)
expect_error(
    checkDoppelgangers(mini, columns = "gender"),
    "At least two"
)

## no duplicates: no warning and no flagged pairs
expect_silent(checkDoppelgangers(mini))
res <- checkDoppelgangers(mini)
expect_inherits(res, "DataFrame")
expect_identical(nrow(res), 0L)
expect_identical(
    names(res),
    c("primary1", "primary2", "similarity", "compared")
)
sim <- metadata(res)$similarity
expect_identical(dim(sim), c(30L, 30L))
expect_identical(rownames(sim), patients)
expect_true(isSymmetric(sim))
expect_true(all(sim[upper.tri(sim)] < tanh(0.99)))
expect_identical(metadata(res)$minSimilarity, tanh(0.99))
## columns with no values are dropped
isAllNA <- vapply(cd, function(v) all(is.na(v)), logical(1L))
allNA <- names(cd)[isAllNA]
expect_identical(metadata(res)$columns, setdiff(names(cd), allNA))

## a patient entered twice under different IDs is flagged
dup <- plantDuplicate(
    mini,
    from = patients[3],
    to = patients[12],
    change = list(days_to_last_followup = 1000L)
)
expect_warning(checkDoppelgangers(dup), "duplicate patients.*\\(1\\)")
res <- suppressWarnings(checkDoppelgangers(dup))
expect_identical(nrow(res), 1L)
expect_identical(res$primary1, patients[3])
expect_identical(res$primary2, patients[12])
expect_true(res$similarity > 0.85 && res$similarity < 1)
row3 <- as.matrix(as.data.frame(cd[patients[3], ]))
both <- !is.na(row3)
compared <- sum(both[, metadata(res)$columns])
expect_identical(res$compared, compared)

## pairs are ordered by decreasing similarity; an exact copy (ID included)
## scores 1
dup2 <- plantDuplicate(
    dup,
    from = patients[20],
    to = patients[25],
    change = list(patientID = patients[20])
)
res <- suppressWarnings(checkDoppelgangers(dup2))
expect_identical(res$primary1, patients[c(20, 3)])
expect_identical(res$primary2, patients[c(25, 12)])
expect_equal(res$similarity[1L], 1)
res <- suppressWarnings(checkDoppelgangers(dup2, minSimilarity = 1))
expect_identical(res$primary1, patients[20])

## 'columns' restricts the comparison
cols <- c("gender", "vital_status", "years_to_birth", "pathologic_stage")
res <- suppressWarnings(checkDoppelgangers(dup, columns = cols))
expect_identical(metadata(res)$columns, cols)
expect_true(all(res$compared <= length(cols)))
expect_true(
    any(res$primary1 == patients[3] & res$primary2 == patients[12])
)

## columns that are not atomic vectors are skipped, or refused if named
nested <- dup
colData(nested)$nested <- S4Vectors::DataFrame(a = seq_along(patients))
res <- suppressWarnings(checkDoppelgangers(nested))
expect_false("nested" %in% metadata(res)$columns)
expect_error(
    checkDoppelgangers(nested, columns = c("gender", "nested")),
    "atomic.*nested"
)

## the similarities match doppelgangR's phenotype check of an ExpressionSet
if (requireNamespace("Biobase", quietly = TRUE)) {
    pdata <- as.data.frame(colData(dup))
    pdata <- pdata[, metadata(res)$columns]
    exprs <- matrix(0, nrow = 1L, ncol = nrow(pdata),
        dimnames = list("g", rownames(pdata)))
    pheno <- Biobase::AnnotatedDataFrame(pdata)
    eset <- Biobase::ExpressionSet(exprs, phenoData = pheno)
    other <- eset[, rev(seq_len(ncol(eset)))]
    expected <- doppelgangR::phenoFinder(list(eset, other))
    expected <- expected[, rownames(pdata)]
    res <- suppressWarnings(checkDoppelgangers(dup))
    expect_equal(metadata(res)$similarity, expected)
}
