# Check the Bray-Curtis partition and independently reproduce saved site pairs.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
setwd(dirname(dirname(normalizePath(script))))
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
suppressPackageStartupMessages(library(data.table))
source("code/01_config.R")
source("code/02_helpers.R")

# Both PREDICTS workflows consume named site-by-taxon abundance vectors.
archived <- new.env()
sys.source(file.path(archived_bii_dir, "code", "02_helpers.R"), envir = archived)
for (similarity in list(balanced_bray_similarity, archived$balanced_bray_similarity)) {
  stopifnot(similarity(c(a = 10), c(b = 2)) == 0,
            similarity(c(a = 10), c(a = 0)) == 0,
            similarity(c(a = 0), c(a = 10)) == 0,
            is.na(similarity(c(a = 0), c(a = 0))),
            similarity(c(a = 10, b = 6), c(b = 2, a = 10)) == 1,
            isTRUE(all.equal(similarity(c(a = 5, b = 8), c(c = 2, a = 3)), .6)))
}

pairs <- as.data.table(readRDS(composition_pairs_path))
stopifnot(nrow(pairs) > 0L, all(pairs$similarity >= 0 & pairs$similarity <= 1))
set.seed(random_seed)
sample_pairs <- pairs[sample.int(nrow(pairs), min(10000L, nrow(pairs)))]
records <- as.data.table(readRDS(prepared_composition_path))
records <- records[site_id %chin% c(sample_pairs$baseline_site_id, sample_pairs$target_site_id)]
sites <- split(records, by = "site_id", keep.by = FALSE)

tutorial_similarity <- function(reference, target) {
  x <- sites[[reference]]
  y <- sites[[target]]
  x_total <- sum(x$raw_measurement)
  y_total <- sum(y$raw_measurement)
  if (x_total == 0 && y_total == 0) return(NA_real_)
  if (x_total == 0 || y_total == 0) return(0)
  shared <- sum(pmin(x$raw_measurement, y$raw_measurement[match(x$species_id, y$species_id)]), na.rm = TRUE)
  balanced_excess <- min(x_total - shared, y_total - shared)
  1 - balanced_excess / (shared + balanced_excess)
}
expected <- mapply(tutorial_similarity, sample_pairs$baseline_site_id, sample_pairs$target_site_id)
stopifnot(isTRUE(all.equal(sample_pairs$similarity, expected, tolerance = 1e-12, check.attributes = FALSE)))
cat("PASS: balanced Bray-Curtis edge cases and", nrow(sample_pairs), "saved PREDICTS pairs.\n")
