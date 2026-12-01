# Initial EPPA–Demeter BII results and verification

## Updated Demeter delivery

The updated projection uses the November 25 delivery and its distinct natural
grassland, grazed pasture, natural forest, and managed forest classes. Managed
forest uses the PREDICTS plantation response as a proxy. Natural grassland and
natural forest use local LUH2 primary and secondary shares. [Delivery selector and crosswalk](README.md#run-the-workflow)

Under the six-group AEZ model, global BAU BII is 77.58% in 2010 and 77.45% in
2050. Scored coverage expands from 94.81% to 97.34% of modeled land as the
unscored `other` class shrinks. The two dates therefore represent different
scored areas. [Updated global results](output/balanced_bray_curtis/updated/aez-taxon/tables/global.csv)

All 136 updated intervals with paired opening and closing snapshots have
stock–flow residuals above the audit tolerances. In BAU from 2010 to 2015,
the snapshots show about 2.45 million km² less `other` land on the spherical
grid, while the binary file records zero net change for that class. The
updated BII uses the NetCDF stocks. [Interval audit](output/balanced_bray_curtis/updated/audit/inventory.csv) ·
[Stocks and net flows by class](output/balanced_bray_curtis/updated/audit/stocks_and_net_flows_by_class.csv)

## Initial delivery data

Kanishka supplied **17 scenarios**, with one Demeter 2.0.0 NetCDF snapshot and
one binary transition file every five years from **2010 through 2050**. The
scenarios are business as usual (BAU), lower and higher trade, low and high
climate effects on crops only, low and high climate effects on crops and
livestock, lower and higher yield constraints, lower and higher meat-demand
elasticity, lower and higher population growth, lower and higher GDP growth,
and the combined Low All and High All assumptions. [Delivered scenario inventory](output/balanced_bray_curtis/audit/scenarios.csv) ·
[Published scenario definitions](https://agupubs.onlinelibrary.wiley.com/doi/10.1029/2026MS005896)

The audit read all **153 map–transition pairs and 19,284,539 binary records**.
The grid, decoded IDs, and net land movement agree across the two types of
Demeter output. A single area factor of 0.995501558 brought the map-derived
areas onto the binary area convention. Across the 136 intervals with both
opening and closing maps, the largest cell-class residual was **0.00261 km²**
after that adjustment. The 17 transition files for 2010 have no opening map
in this delivery. The log folders are empty. Independent reconciliation to
the original EPPA regional allocations would require the input allocations.
[Transition audit](output/balanced_bray_curtis/audit/inventory.csv) ·
[Gross land-use transitions by region and class pair](output/balanced_bray_curtis/audit/flows_by_pair_region.csv)

The converter’s folder path now resolves from its own location and points to
BAU. I ran it from outside the repository and checked the new long and wide
exports on actual binary files. Four scenario names exceed the binary field’s
32-byte width. The new reader verifies the stored prefix and uses the full
name from the matched scenario files. [Long-format example](output/audit/high_meat_2050_transitions.csv.gz) ·
[Wide-format example](output/audit/bau_2015_transitions_wide.csv.gz)

## Global projections

BII is relative to minimally used primary vegetation. Cells with some
classified land contribute in proportion to their scored area. Headline
coverage is **96.87 million km²**, or **73.4%** of Demeter’s terrestrial area,
in every mode. The remaining **35.10 million km²** is in the broad
`other` class, which is unscored. The supplied 2010 maps differ slightly
between some runs, so each trajectory uses its own opening snapshot.

| Coefficient mode | 2010 BAU | 2050 BAU | 2050 Low All | 2050 High All |
|---|---:|---:|---:|---:|
| Eight-study AEZ, six taxa | 69.33% | 68.84% | 69.30% | 68.45% |
| Eight-study AEZ, pooled taxa | 67.41% | 66.72% | 67.30% | 66.49% |
| Global, six taxa | 69.11% | 68.74% | 69.10% | 68.38% |
| Global, pooled taxa | 67.54% | 66.88% | 67.40% | 66.71% |

[Global BII by scenario](output/balanced_bray_curtis/aez-taxon/tables/global.csv) · [Continent results](output/balanced_bray_curtis/aez-taxon/tables/continent.csv) · [AEZ results](output/balanced_bray_curtis/aez-taxon/tables/aez.csv) · [Global trajectories](output/balanced_bray_curtis/aez-taxon/figures/global_trajectories.png)

## Crosswalk sensitivity and limits

Demeter combines natural and managed forest, and combines natural grassland
and pasture. The baseline crosswalk uses 2010 LUH2 to estimate the ecological
mixtures in those classes and holds the shares fixed. At the 2010 BAU
baseline, direct cell data supplied the split for **74.0% of forest area** and
**93.1% of grass area**. Neighborhood, AEZ and domain profiles supplied the
remainder. The source fields in the grid lookup allow those assumptions to
be audited by location. [Mixture-source coverage](output/crosswalk_source_coverage_2010_bau.csv) ·
[Crosswalk and geography lookup](output/grid_lookup.csv)

The six-group model uses balanced Bray–Curtis and GTAP climate groups. The sensitivity table gives the effect of mapping all forest to secondary vegetation or all grass to pasture, with each assumption applied separately. [Crosswalk sensitivity table](output/balanced_bray_curtis/aez-taxon/tables/crosswalk_sensitivity.csv)

The projections represent the land-use response to the scenario, with
climate acting through its effect on the land-cover inputs. They inherit
the ecological limits of applying pressure-class coefficients to mixed 0.5°
cells, including a single AEZ and country assignment per cell. Coastal cells
can fall outside both country centers and overlapping country polygons.
Three such cells in this delivery appear as unassigned, unscored area in the
country and continent coverage tables. Each score represents responses
associated with that year’s land cover at the resolution of a Demeter grid
cell. Recovery timing is outside the model. [Existing PREDICTS workflow](../01_predicts_modeling/README.md)

## Verification

The baseline crosswalk covers 612 combinations of four coefficient models, 17 scenarios and nine years. Verification checks scored area, the component product, taxon aggregation, regional tables and the values and masks in each BII raster. [Baseline verification](output/balanced_bray_curtis/verification.csv)
