# Run from the repository root:
# Rscript --vanilla 01_predicts_modeling/code/review_coefficients.R
# Read saved responses only; do not refit models or change production outputs.
library(data.table)
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])
root <- dirname(dirname(normalizePath(script)))
output <- Sys.getenv("PREDICTS_OUTPUT_DIR", file.path(root, "output", "15_balanced_bray_curtis"))
source_path <- file.path(output, "03_coefficients/selected_response_coefficients.csv")
r <- fread(source_path)
r <- r[pressure_class != "primary_minimal"]
stopifnot(!anyDuplicated(r[, .(aez, pressure_class, taxon_group)]))
long <- rbindlist(lapply(c("abundance", "composition"), function(component) {
  r[, .(aez, aez_group, pressure_class, taxon_group, component = component,
         coefficient = get(paste0(component, "_relative")),
         scope = get(paste0(component, "_estimate_scope")),
         local_studies = get(paste0(component, "_n_studies")),
         taxon_local_studies = get(paste0("taxon_", component, "_n_studies")))]
}))
stopifnot(all(is.finite(long$coefficient)), all(long$scope %in% c("aez", "aez_group", "global")))
long[, above_one := coefficient > 1]
summary <- long[, .(
  total = .N, above_one = sum(above_one),
  above_aez = sum(above_one & scope == "aez"),
  above_climate = sum(above_one & scope == "aez_group"),
  above_global = sum(above_one & scope == "global"),
  all_aez = sum(scope == "aez"), all_climate = sum(scope == "aez_group"),
  all_global = sum(scope == "global")
), by = .(aez, aez_group, component)]
summary <- summary[order(as.integer(sub("AEZ", "", aez)), component)]
stopifnot(all(summary$total == 36L), all(summary$above_one == summary$above_aez + summary$above_climate + summary$above_global))
display <- summary[, .(AEZ = aez, Component = component, `Above 1 (of 36)` = above_one,
  `Above 1: AEZ / climate / global` = paste(above_aez, above_climate, above_global, sep = " / "),
  `All 36: AEZ / climate / global` = paste(all_aez, all_climate, all_global, sep = " / "))]
md <- function(x) c(
  paste0("| ", paste(names(x), collapse=" | "), " |"),
  paste0("| ", paste(rep("---", ncol(x)), collapse=" | "), " |"),
  apply(as.data.frame(x), 1, function(row) paste0("| ", paste(trimws(row), collapse=" | "), " |")))
lines <- c("# Coefficients above one by AEZ", "",
  "The [uncertainty summary](../05_uncertainty/summary.md) distinguishes numerical exports from estimable responses. In particular, urban composition for amphibians, mammals and reptiles is not estimable under the current model.", "",
  paste0("Source: ", source_path, ". Recreate with `Rscript --vanilla 01_predicts_modeling/code/review_coefficients.R`."), "",
  "Each component has 36 non-reference coefficients per AEZ: six target classes × six taxa. Targets are primary_other, secondary, plantation, cropland, pasture and urban. Taxa are Amphibians, Birds, Invertebrates, Mammals, Plants and Reptiles. Primary-minimal is the reference (= 1) and is excluded. Counts use unrounded values strictly greater than 1; they are descriptive, not significance tests.", "",
  "AEZ = prediction from the AEZ-interaction model; climate = prediction from the climate-group-interaction model; global = prediction from the global model. AEZ estimates still share information through the joint model and are not separate fits to each zone. The GTAP groups are AEZ1–6 tropical, AEZ7–12 temperate and AEZ13–18 boreal. Repeated fallback coefficients across AEZs are not independent estimates.", "",
  md(display), "", "## Land-use detail", "",
  "For each AEZ and target land use, counts are out of six taxa. Scope describes the selected coefficient source. Local studies are pooled across taxa, not the study count for every individual taxon.", "")
detail <- long[, .(`Above 1 (of 6)` = sum(above_one), Scope = paste(unique(scope), collapse=", "),
  `Local studies` = unique(local_studies)), by=.(AEZ=aez, Component=component, Target=pressure_class)]
detail <- detail[order(as.integer(sub("AEZ", "", AEZ)), Target, Component)]
lines <- c(lines, md(detail), "", "## Individual coefficients above one", "",
  "Values displayed to six decimal places; inclusion is based on full precision. Taxon studies show direct local evidence for that taxon, not the evidence supporting a pooled fallback estimate.", "")
flags <- long[above_one == TRUE][order(as.integer(sub("AEZ", "", aez)), pressure_class, taxon_group, component)]
flags <- flags[, .(AEZ=aez, Target=pressure_class, Taxon=taxon_group, Component=component,
  Ratio=sprintf("%.6f", coefficient), Scope=scope, `Local studies`=local_studies, `Taxon studies`=taxon_local_studies)]
writeLines(c(lines, md(flags)), file.path(root, "coefficient_review.md"))
print(display)
print(long[, .(total=.N, above_one=sum(above_one)), by=component])

# A source-specific rate divides by all coefficients at that source, not by
# the total number of above-one coefficients. Keep the audit-valid version
# separate so prior exported counts remain traceable.
uncertainty_path <- file.path(output,"05_uncertainty/coefficient_uncertainty.csv")
if(file.exists(uncertainty_path)) {
  u <- fread(uncertainty_path)
  verified <- merge(long,u[,.(aez,pressure_class,taxon_group,component,published_ratio)],
    by=c("aez","pressure_class","taxon_group","component"))
  stopifnot(nrow(verified)==nrow(long),max(abs(verified$coefficient-verified$published_ratio))<1e-10)
  rates <- function(z) {
    ans <- z[,.(above=sum(published_ratio>1),total=.N),by=.(scope,component)]
    ans[, Rate:=sprintf("%d / %d (%.1f%%)",above,total,100*above/total)]
    ans <- dcast(ans,scope~component,value.var="Rate")
    ans[match(c("aez","aez_group","global"),scope)]
  }
  unique_u <- unique(u,by="key")
  writeLines(c("# Above-one percentages by coefficient source", "",
    "Denominator: all non-reference coefficients from that source, separately by component. Above-one is descriptive and does not mean significantly above one.", "",
    "## Original exported AEZ rows", "",md(rates(u)), "",
    "## Estimable AEZ rows only", "",md(rates(u[ratio_estimable==TRUE])), "",
    "The estimability audit excludes urban abundance for amphibians/reptiles and urban composition for amphibians/mammals/reptiles. AEZ-specific selected predictions are all estimable. Climate/global rows can repeat the same source response across zones.", "",
    "## Distinct estimable source responses", "",md(rates(unique_u[ratio_estimable==TRUE])), "",
    "Repeated climate-group or global predictions are counted once here. This is a descriptive sensitivity check, not a test that one coefficient source systematically produces larger responses. Sources cover different land-use/taxon combinations and differ in data support."),
    file.path(root,"coefficient_source_percentages.md"))
}
