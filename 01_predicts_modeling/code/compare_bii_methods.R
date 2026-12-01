# Thresholds select existing AEZ/climate-group/global coefficients, not refits.
followup <- file.path(output_dir,"06_meeting_followup")
selected <- fread(file.path(followup,"selected_coefficients_5_vs_8.csv"))
inference <- fread(file.path(followup,"candidate_response_inference.csv"))
taxa <- sort(unique(selected$taxon_group))
methods <- c("Global_taxon","AEZ8","AEZ5")
stopifnot(length(taxa)==6L,all(selected$threshold %in% c(5,8)))
# Load only reusable LUH2 readers, avoiding production workflow side effects.
for(expr in parse(file.path(code_dir,"05_project_luh2.R"))) {
  if(is.call(expr) && identical(expr[[1]],as.name("<-")) &&
    as.character(expr[[2]]) %in% c("luh2_layer","read_luh2_fractions","make_context_rasters")) eval(expr)
}
project_method <- function(coefficients,fractions,aez_code,base,geography) {
  components <- setNames(lapply(c("abundance","composition"),function(component_name) {
    out <- matrix(NA_real_,nrow(fractions),length(taxa),dimnames=list(NULL,taxa))
    for(taxon_name in taxa) {
      lookup <- matrix(NA_real_,18,ncol(fractions))
      for(j in seq_len(ncol(fractions))) {
        z <- coefficients[component==component_name & taxon_group==taxon_name &
          pressure_class==colnames(fractions)[j]]
        if(geography) {
          stopifnot(!anyDuplicated(z$aez))
          lookup[,j] <- z$inference_ratio[match(aez_groups$aez,z$aez)]
        } else {
          stopifnot(nrow(z)==1L)
          lookup[,j] <- z$inference_ratio
        }
      }
      if (component_name == "composition") lookup <- pmin(lookup, 1)
      cell_coef <- if(geography) lookup[aez_code,,drop=FALSE] else lookup[rep(1L,nrow(fractions)),,drop=FALSE]
      term <- fractions*cell_coef
      term[is.finite(fractions)&fractions<=1e-12] <- 0
      v <- rowSums(term)
      v[!base] <- NA_real_
      out[,taxon_name] <- v
    }
    out
  }),c("abundance","composition"))
  components$bii <- components$abundance*components$composition
  components
}
projections <- list()
for(year_value in luh2_years) {
  message("Projecting the three coefficient methods for ",year_value)
  luh <- read_luh2_fractions(year_value)
  fractions <- values(luh$fractions,mat=TRUE)
  context <- make_context_rasters(luh$fractions[[1]])
  weights <- values(terra::sds(luh2_static_path)[["carea"]]*luh$land_fraction,mat=FALSE)
  az <- values(context$aez,mat=FALSE)
  code <- values(context$continent,mat=FALSE)
  continent <- context$continent_lookup$continent[match(code,context$continent_lookup$continent_code)]
  base <- is.finite(weights)&weights>0&rowSums(is.finite(fractions))==ncol(fractions)&is.finite(az)
  stopifnot(max(abs(rowSums(fractions[base,,drop=FALSE])-1))<1e-7)
  results <- list(
    Global_taxon=project_method(inference[scope=="global"],fractions,az,base,FALSE),
    AEZ8=project_method(selected[threshold==8],fractions,az,base,TRUE),
    AEZ5=project_method(selected[threshold==5],fractions,az,base,TRUE))
  projections[[as.character(year_value)]] <- list(results=results,weights=weights,
    aez=az,continent=continent,base=base,fractions=fractions)
}
first <- projections[[1]]
stopifnot(all(vapply(projections,function(z) identical(z$aez,first$aez),logical(1))))
# A fixed terrestrial area and fixed set of cells for both years and all methods.
# Taxon comparisons additionally get broader masks specific to each taxon.
temporal_base <- Reduce(`&`,lapply(projections,`[[`,"base"))
headline_common <- temporal_base & Reduce(`&`,unlist(lapply(projections,function(z)
  lapply(z$results,function(m) rowSums(is.finite(m$bii))==length(taxa))),recursive=FALSE))
taxon_common <- setNames(lapply(taxa,function(tx) temporal_base & Reduce(`&`,
  unlist(lapply(projections,function(z) lapply(z$results,function(m) is.finite(m$bii[,tx]))),recursive=FALSE))),taxa)
supported_taxa <- c("Birds","Invertebrates","Plants")
three_common <- Reduce(`&`,taxon_common[supported_taxa])
cohort_taxa <- list(Overall_equal_six_taxa=taxa,Overall_equal_three_supported_taxa=supported_taxa)
cohort_masks <- list(Overall_equal_six_taxa=headline_common,Overall_equal_three_supported_taxa=three_common)
regions <- c(list(Global=rep(TRUE,length(temporal_base))),
  setNames(lapply(aez_groups$aez,function(a) first$aez %in% match(a,aez_groups$aez)),aez_groups$aez),
  setNames(lapply(c("Africa","Asia","Europe","North America","South America","Oceania"),
    function(x) first$continent %in% x),c("Africa","Asia","Europe","North America","South America","Oceania")))
aggregate_values <- function(value,mask,weights,base,region_mask) {
  keep <- mask & region_mask & is.finite(value)
  denom <- sum(weights[base & region_mask])
  area <- sum(weights[keep]); n <- sum(keep)
  data.table(bii=if(area>0) weighted.mean(value[keep],weights[keep]) else NA_real_,
    bii_cell_capped=if(area>0) weighted.mean(pmin(1,pmax(0,value[keep])),weights[keep]) else NA_real_,
    area_km2=area,potential_area_km2=denom,area_coverage=if(denom>0) area/denom else NA_real_,
    cells=n,area_fraction_above_one=if(area>0) sum(weights[keep & value>1])/area else NA_real_)
}
summaries <- list(); differences <- list(); source_shares <- list()
for(year_name in names(projections)) {
  z <- projections[[year_name]]
  for(method_name in methods) {
    res <- z$results[[method_name]]
    for(taxon_name in c(names(cohort_taxa),taxa)) {
      v <- if(taxon_name %in% names(cohort_taxa)) rowMeans(res$bii[,cohort_taxa[[taxon_name]],drop=FALSE]) else res$bii[,taxon_name]
      for(mask_type in c("Common across methods and years","Method supported area")) {
        mask <- if(mask_type=="Method supported area") z$base & is.finite(v) else
          if(taxon_name %in% names(cohort_masks)) cohort_masks[[taxon_name]] else taxon_common[[taxon_name]]
        w <- if(mask_type=="Method supported area") z$weights else first$weights
        base <- if(mask_type=="Method supported area") z$base else temporal_base
        for(region_name in names(regions)) {
          s <- aggregate_values(v,mask,w,base,regions[[region_name]])
          s[,`:=`(year=as.integer(year_name),method=method_name,taxon_group=taxon_name,
            region=region_name,aggregation=if(region_name=="Global") "Global" else
              if(startsWith(region_name,"AEZ")) "AEZ" else "Continent",
            mask=mask_type,weight_year=if(mask_type=="Method supported area") as.integer(year_name) else luh2_years[1])]
          summaries[[length(summaries)+1L]] <- s
        }
      }
    }
  }
  for(comparison_method in c("AEZ8","AEZ5")) {
    a <- z$results[[comparison_method]]; g <- z$results$Global_taxon
    delta <- a$bii-g$bii
    # Exact symmetric decomposition, assigning half of the interaction to each.
    contribution_a <- (a$abundance-g$abundance)*(a$composition+g$composition)/2
    contribution_c <- (a$composition-g$composition)*(a$abundance+g$abundance)/2
    stopifnot(max(abs(delta-contribution_a-contribution_c),na.rm=TRUE)<1e-10)
    for(cohort_name in names(cohort_taxa)) for(region_name in names(regions)) {
      tx <- cohort_taxa[[cohort_name]]
      ok <- cohort_masks[[cohort_name]] & regions[[region_name]]
      w <- first$weights[ok]; area <- sum(w)
      mean_delta <- rowMeans(delta[,tx,drop=FALSE])[ok]
      differences[[length(differences)+1L]] <- data.table(year=as.integer(year_name),
        method=comparison_method,taxon_group=cohort_name,region=region_name,aggregation=if(region_name=="Global") "Global" else
          if(startsWith(region_name,"AEZ")) "AEZ" else "Continent",area_km2=area,
        area_coverage=area/sum(first$weights[temporal_base & regions[[region_name]]]),
        difference_pp=if(area>0) 100*weighted.mean(mean_delta,w) else NA_real_,
        mean_absolute_cell_difference_pp=if(area>0) 100*weighted.mean(abs(mean_delta),w) else NA_real_,
        absolute_cell_impact_pp_km2=if(area>0) sum(100*abs(mean_delta)*w) else 0,
        abundance_contribution_pp=if(area>0) 100*weighted.mean(rowMeans(contribution_a[,tx,drop=FALSE])[ok],w) else NA_real_,
        composition_contribution_pp=if(area>0) 100*weighted.mean(rowMeans(contribution_c[,tx,drop=FALSE])[ok],w) else NA_real_)
    }
  }
  # Fraction of projected non-reference land-use exposure supplied by each source.
  for(th in c(8L,5L)) for(comp in c("abundance","composition")) for(zone in aez_groups$aez) {
    ok <- z$base & z$aez %in% match(zone,aez_groups$aez)
    exposure <- colSums(z$fractions[ok,,drop=FALSE]*z$weights[ok])
    zz <- copy(selected[threshold==th & component==comp & aez==zone &
      pressure_class %in% setdiff(projection_pressure_classes,reference_pressure_class)])
    zz[,exposure_km2:=exposure[match(pressure_class,names(exposure))]/length(taxa)]
    zz[,source:=fifelse(is.finite(inference_ratio),scope,"not_estimable")]
    ss <- zz[,.(exposure_km2=sum(exposure_km2),coefficient_entries=.N,
      low_effective_df_entries=sum(is.finite(cluster_df)&cluster_df<4)),by=source]
    ss[,`:=`(year=as.integer(year_name),threshold=th,component=comp,aez=zone,
      exposure_share=if(sum(exposure_km2)>0) exposure_km2/sum(exposure_km2) else NA_real_)]
    source_shares[[length(source_shares)+1L]] <- ss
  }
}
summary <- rbindlist(summaries); diff <- rbindlist(differences)
diff[aggregation=="AEZ",global_absolute_impact_share:=absolute_cell_impact_pp_km2/
  sum(absolute_cell_impact_pp_km2),by=.(year,method,taxon_group)]
diff[aggregation=="AEZ",rank_absolute_mean_gap:=frank(-abs(difference_pp),ties.method="min",na.last="keep"),by=.(year,method,taxon_group)]
diff[aggregation=="AEZ",rank_absolute_global_impact:=frank(-absolute_cell_impact_pp_km2,ties.method="min"),by=.(year,method,taxon_group)]
save_analysis(summary,"bii_summary_all")
save_analysis(summary[aggregation=="AEZ" & taxon_group %in% names(cohort_taxa)],"bii_by_aez")
save_analysis(summary[aggregation=="Continent" & taxon_group %in% names(cohort_taxa)],"bii_by_continent")
save_analysis(summary[aggregation=="Global"],"bii_global_by_taxon")
save_analysis(diff,"aez_vs_global_differences")
save_analysis(rbindlist(source_shares),"coefficient_source_landuse_exposure")
common <- summary[mask=="Common across methods and years"]
wide <- dcast(common,method+region+aggregation+taxon_group+area_coverage+area_km2~year,value.var="bii")
wide[,change_2015_2030_pp:=100*(`2030`-`2015`)]
save_analysis(wide,"bii_temporal_changes_common_area")
threshold_wide <- dcast(common,year+region+aggregation+taxon_group+area_coverage~method,value.var="bii")
threshold_wide[,`:=`(AEZ8_minus_Global_pp=100*(AEZ8-Global_taxon),
  AEZ5_minus_Global_pp=100*(AEZ5-Global_taxon),AEZ5_minus_AEZ8_pp=100*(AEZ5-AEZ8))]
save_analysis(threshold_wide,"bii_method_comparison_wide")
# Record coefficient shifts and support, with no claim of significance for gaps.
global <- inference[scope=="global",.(component,pressure_class,taxon_group,global_ratio=inference_ratio)]
shifts <- merge(selected,global,by=c("component","pressure_class","taxon_group"),all.x=TRUE)
shifts[,selected_minus_global:=inference_ratio-global_ratio]
save_analysis(shifts,"selected_vs_global_coefficient_shifts")
# Independent check against the existing 2015 projection matrices.
old <- readRDS(file.path(tmp_dir,"meeting_followup/projection_cache.rds"))
for(method_name in methods) {
  new <- projections[["2015"]]$results[[method_name]]$bii
  previous <- old$surfaces[[method_name]][,taxa,drop=FALSE]
  stopifnot(identical(is.finite(new[first$base,,drop=FALSE]),is.finite(previous[first$base,,drop=FALSE])),
    max(abs(new[first$base,,drop=FALSE]-previous[first$base,,drop=FALSE]),na.rm=TRUE)<1e-10)
}
saveRDS(list(projections=projections,headline_common=headline_common,taxon_common=taxon_common,
  three_common=three_common,cohort_taxa=cohort_taxa,cohort_masks=cohort_masks,
  temporal_base=temporal_base,taxa=taxa,methods=methods),file.path(analysis_cache,"projections.rds"))
print(summary[region=="Global" & taxon_group=="Overall_equal_six_taxa",
  .(year,method,mask,bii,area_coverage)])
message("Three-method projections reproduced 2015; 2030 and all summaries written")
