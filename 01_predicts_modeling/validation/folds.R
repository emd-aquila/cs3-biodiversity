# Build shared folds for both response components, including all studies from
# a Source_ID and all Source_IDs that share a known DOI in the same fold.
source_folds <- function(site, pairs, raw_path, fold_count, seed) {
  studies <- unique(c(site$study_id, pairs$study_id))
  raw <- readRDS(raw_path)
  identifiers <- unique(data.table(study_id = as.character(raw$SS), source_id = as.character(raw$Source_ID)))
  rm(raw)
  identifiers <- identifiers[study_id %chin% studies]
  stopifnot(!anyNA(identifiers$source_id), !anyDuplicated(identifiers$study_id),
            setequal(identifiers$study_id, studies))
  references <- Sys.glob(file.path(dirname(raw_path), "predicts_references_*.csv"))
  stopifnot(length(references) > 0L)
  doi <- unique(rbindlist(lapply(references, fread, select = c("Source_ID", "DOI"))))
  doi[, DOI := sub("[[:punct:]]+$", "", sub("^https?://(dx[.])?doi[.]org/|^doi:[[:space:]]*", "",
                                           tolower(trimws(DOI))))]
  doi <- unique(doi[!is.na(DOI) & grepl("^10[.][0-9]+/", DOI)])
  # Some reference versions contain conflicting DOI strings. Keep all
  # connected Source_IDs together rather than choosing one DOI per source.
  ids <- unique(c(identifiers$source_id, doi$Source_ID))
  parent <- seq_along(ids)
  root <- function(i) {
    while (parent[i] != i) i <- parent[i]
    i
  }
  for (linked in split(match(doi$Source_ID, ids), doi$DOI)) {
    anchors <- unique(vapply(linked, root, integer(1)))
    parent[anchors] <- min(anchors)
  }
  identifiers[, source_group := ids[vapply(match(source_id, ids), root, integer(1))]]

  n_sites <- identifiers[site[, .(n_sites = .N), by = study_id], on = "study_id"][,
    .(n_sites = sum(n_sites)), by = source_group]
  n_pairs <- identifiers[pairs[, .(n_pairs = .N), by = study_id], on = "study_id"][,
    .(n_pairs = sum(n_pairs), n_composition_studies = .N), by = source_group]
  sizes <- merge(n_sites, n_pairs, by = "source_group", all = TRUE)
  setnafill(sizes, fill = 0, cols = c("n_sites", "n_pairs", "n_composition_studies"))
  # A single large study can dominate the raw pair count because each target
  # has many reference pairs. Balance study coverage and use square-root pair
  # counts so that source can still share a fold with other composition studies.
  workload <- cbind(sources = 1, sizes$n_sites, sizes$n_composition_studies, sqrt(sizes$n_pairs))
  weights <- sweep(workload, 2L, colSums(workload), "/")
  set.seed(seed)
  order_groups <- order(-rowSums(weights), runif(nrow(sizes)))
  load <- matrix(0, fold_count, ncol(weights))
  folds <- integer(nrow(sizes))
  for (i in order_groups) {
    cost <- drop(load %*% weights[i, ])
    candidates <- which(cost == min(cost))
    fold <- candidates[sample.int(length(candidates), 1L)]
    folds[i] <- fold
    load[fold, ] <- load[fold, ] + weights[i, ]
  }
  sizes[, fold := folds]
  result <- sizes[identifiers, .(study_id, source_id, source_group, fold), on = "source_group"]
  stopifnot(setequal(result$fold, seq_len(fold_count)),
            result[, all(uniqueN(fold) == 1L), by = source_group][, all(V1)])
  setorder(result, fold, source_group, study_id)
  result
}

eligible_reference_pairs <- function(pairs, site, reference) {
  baseline <- site[pressure_class == reference, .(study_id, baseline_site_id = site_id,
                                                  baseline_aez = aez, baseline_taxon = taxon_group)]
  stopifnot(!anyDuplicated(baseline, by = c("study_id", "baseline_site_id")))
  matched <- baseline[pairs, on = c("study_id", "baseline_site_id")]
  matched[aez == baseline_aez & taxon_group == baseline_taxon, names(pairs), with = FALSE]
}

training_support <- function(train, component, reference) {
  if (component == "abundance") {
    reference_studies <- train[pressure_class == reference, unique(study_id)]
    train <- train[study_id %chin% reference_studies]
  }
  list(aez = train[, .(n_local = uniqueN(study_id)), by = .(aez, pressure_class)],
       group = train[, .(n_group = uniqueN(study_id)), by = .(aez_group, pressure_class)])
}
