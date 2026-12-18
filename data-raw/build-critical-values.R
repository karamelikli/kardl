# Run from the package root: Rscript --vanilla data-raw/build-critical-values.R
# Sources, coverage and publication-audit limits: data-raw/README.md.
tab <- read.csv("data-raw/critical-values.csv",
  stringsAsFactors = FALSE,
  colClasses = c(
    "character", "integer", "integer", "integer", "character",
    "numeric", "numeric"
  ), na.strings = ""
)
stopifnot(
  identical(
    names(tab),
    c("method", "case", "k", "n", "significance", "L", "U")
  ),
  nrow(tab) == 1408L, all(is.finite(tab$L)), all(is.finite(tab$U))
)
key <- paste(tab$method, tab$case, tab$k, tab$n, tab$significance, sep = ":")
stopifnot(!anyDuplicated(key))
expected <- rbind(
  transform(expand.grid(
    case = 1:5, k = 0:10,
    significance = c("0.10", "0.05", "0.025", "0.01"),
    stringsAsFactors = FALSE
  ), method = "pssf", n = NA_integer_),
  transform(expand.grid(
    case = c(1L, 3L, 5L), k = 0:10,
    significance = c("0.10", "0.05", "0.025", "0.01"),
    stringsAsFactors = FALSE
  ), method = "psst", n = NA_integer_),
  transform(expand.grid(
    case = 2:5, k = 0:7, n = seq(30L, 80L, 5L),
    significance = c("0.10", "0.05", "0.01"),
    stringsAsFactors = FALSE
  ), method = "narayan")
)
expected_key <- paste(expected$method, expected$case, expected$k,
  expected$n, expected$significance,
  sep = ":"
)
stopifnot(setequal(key, expected_key))
methods <- c("pssf", "psst", "narayan")
.kardl_critical_values <- lapply(methods, function(method) {
  rows <- tab[tab$method == method, ]
  group <- paste(rows$case, rows$k,
    ifelse(is.na(rows$n), "asymptotic", rows$n),
    sep = ":"
  )
  lapply(split(rows, group), function(x) {
    significance <- if (method == "narayan") {
      c("0.10", "0.05", "0.01")
    } else {
      c("0.10", "0.05", "0.025", "0.01")
    }
    x <- x[match(significance, x$significance), ]
    result <- x[, c("L", "U"), drop = FALSE]
    rownames(result) <- significance
    result
  })
})
names(.kardl_critical_values) <- c("pssf", "psst", "narayan")
save(
  .kardl_critical_values,
  file = "R/sysdata.rda",
  compress = "xz",
  version = 2
)
cat("Saved 1,408 rows / 2,816 entries in R/sysdata.rda.\n")
