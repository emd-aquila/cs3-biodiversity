# Draft methods: PREDICTS and calculation of BII

Drafted 6 October 2026 against the current model code and saved outputs. The manuscript text below describes the implemented calculation; author notes identify issues to resolve before submission.

## The PREDICTS Database

The Projecting Responses of Ecological Diversity In Changing Terrestrial Systems (PREDICTS) database is an open-access compilation of local terrestrial biodiversity observations assembled by an international collaboration involving the Natural History Museum, London. It brings together ecological surveys across different land uses and levels of human disturbance, covering vertebrates, invertebrates, plants and fungi. The 2016 public release contained more than 3.2 million records from over 26,000 sites, representing more than 47,000 species. Its construction, coverage and data harmonization are described by [Hudson et al. (2017)](https://doi.org/10.1002/ece3.2579).

PREDICTS records include taxon identities and biodiversity measurements, linked to site coordinates, predominant land use, use intensity, sampling methods and effort, and study, block and site identifiers. The database contains several types of biodiversity measurement; this analysis used abundance records. Raw and, where applicable, effort-corrected measurements allow site-level abundance and community composition to be calculated while accounting for differences in sampling effort within studies. Sampling methods are comparable among sites within a study, but can differ substantially between studies ([Hudson et al., 2017](https://doi.org/10.1002/ece3.2579)).

The local extract used in this analysis contained 4,318,808 records, including 3,671,179 records classified as abundance measurements, before analytical filtering. These are counts of database records, rather than individual organisms or independent sites. The analysis retained six broad taxonomic groups: amphibians, birds, mammals, reptiles, plants and invertebrates.

PREDICTS supports space-for-time analyses of biodiversity responses to land use: differences among surveyed sites are used to estimate responses associated with different land uses. Applying these relationships to future land-use distributions assumes that the spatial relationships provide information about future biodiversity responses. They do not directly measure the trajectory or speed of change following a land conversion ([De Palma et al., 2024](https://adrianadepalma.github.io/BII_tutorial/)).

## Biodiversity Intactness Index

The Biodiversity Intactness Index (BII), proposed by [Scholes and Biggs (2005)](https://doi.org/10.1038/nature03289), describes the average abundance of originally occurring species relative to a reference state with little human disturbance. It aims to represent the extent to which ecological communities retain their original biodiversity. In this interpretation, a BII of 100% represents the reference level, whereas a value of 80% indicates that average abundance of originally occurring species is estimated to be 80% of that level. It does not mean that 20% of species have become extinct.

The PREDICTS implementation estimates BII by combining models of total abundance and compositional similarity to reference communities. The composition component helps distinguish retention of the original community from high abundance maintained by replacement species or altered community structure. Minimally used primary vegetation provides a practical reference in the absence of observations of pristine conditions at every site ([Natural History Museum, BII overview](https://www.nhm.ac.uk/our-science/services/data/biodiversity-intactness-index.html)).

Our implementation adapts this framework using land-use responses that vary among agro-ecological zones (AEZs) and broad taxonomic groups. We used balanced Bray–Curtis similarity, following the current [PREDICTS BII tutorial](https://adrianadepalma.github.io/BII_tutorial/). The resulting indicator is an operational estimate based on separately modelled abundance and community similarity, with equal weighting of broad taxonomic groups; it is not a direct census or a species-weighted calculation of every original population. The current spatial application represents responses to the mapped land-use distribution and does not include separate pressure terms for roads, human population density or direct climate effects.

## Implementation of BII calculation

### Data preparation and response variables

We retained abundance records with the identifiers, coordinates, biodiversity measurements and land-use information required for analysis, and assigned sites to 18 AEZs by spatial intersection with the AEZ polygons. Land use was represented by seven classes: minimally used primary vegetation, other primary vegetation, secondary vegetation, plantation forest, cropland, pasture and urban land. Minimally used primary vegetation was the reference category. Use intensity was not distinguished within the non-primary classes.

We excluded fungal records before constructing both response variables. For abundance, we summed effort-corrected measurements across the remaining taxa at each site. Sites were assigned to AEZs, and unmatched sites were removed before calculating the maximum site abundance within each study. Studies whose remaining maximum was zero were excluded. Each retained site total was divided by its study maximum and square-root transformed. The prepared abundance dataset comprised 29,913 sites from 706 studies. Abundance-model eligibility did not require every study to contain a reference site; direct reference-comparison support was assessed separately during coefficient selection.

For composition, each minimally used primary-vegetation site was paired with other eligible sites in the same study, excluding self-comparisons. Studies required consistent sampling effort among retained sites and more than one recorded species. Raw species abundances were used to calculate balanced Bray–Curtis similarity, and similarity S was transformed as logit[(S + 0.001)/1.002]. This dataset comprised 571,791 reference–target pairs from 236 studies. Pairs were assigned the land use and AEZ of the target site, and could share reference or target sites.

### Mixed-effects models and coefficient selection

We fitted separate linear mixed-effects models for transformed abundance and compositional similarity using maximum likelihood in R's lme4 package. The detailed AEZ models included land-use class, AEZ and taxonomic group as fixed effects, together with land-use-by-AEZ and land-use-by-taxon interactions. These interactions allowed land-use responses to differ by geography and taxon, without fitting a three-way interaction. Composition models also included log10(geographic distance in kilometres + 1). Random intercepts were included for study and sampling block in the abundance models, and for study and target site in the composition models.

AEZ-specific responses were estimated within a joint model fitted across the available AEZs. Additional candidate models replaced AEZ with a broader geographic group or omitted geography entirely. The broader groups were the GTAP climate bands of AEZ1–6 (tropical), AEZ7–12 (temperate) and AEZ13–18 (boreal). The taxon interactions were retained in these candidate fallback models.

We compared coefficient-selection rules requiring either eight or five distinct studies to support an AEZ-level land-use comparison. Support was evaluated separately for abundance and composition and pooled across taxa. For abundance, a contributing study required the target land-use class in the AEZ and a reference site somewhere within that study. For composition, support required eligible reference–target pairs. When AEZ support fell below the threshold, the corresponding broader-group coefficients were used if they met the same threshold; otherwise global coefficients were selected. The thresholds therefore changed which coefficients were used in projection, rather than defining separate model fits. Taxon-specific support counts were retained for interpretation but did not determine this selection.

### Reference normalization

Predictions were generated from fixed effects with random intercepts set to zero, then back-transformed to the response scale. Abundance predictions were squared, and composition predictions were inverse-transformed and bounded to [0, 1]. Composition predictions were evaluated at a common geographic distance of zero kilometres. These back-transformations did not integrate over random-effect or residual variation.

Let a(g,l,t) and c(g,l,t) denote predicted abundance and similarity for geography g, land-use class l and taxonomic group t, and let r denote minimally used primary vegetation. Relative responses were calculated as

\[
A_{g,l,t}=\frac{a(g,l,t)}{a(g,r,t)},
\qquad
C_{g,l,t}=\frac{c(g,l,t)}{c(g,r,t)}.
\]

Both reference responses therefore equal one. The composition denominator is the fitted similarity for a primary-minimal target relative to primary-minimal reference sites, rather than an observed self-comparison. For a single land-use class, BII is the product A × C.

### Spatial projection and aggregation

We applied the response coefficients to LUH2 land-use fractions for 2015 and the configured SSP2-4.5 scenario for 2030. LUH2 classes were combined into primary vegetation, secondary vegetation, cropland, pasture/rangeland and urban land, with fractions normalized over the represented terrestrial area of each cell. Primary vegetation was assigned the minimally used primary response; the spatial crosswalk did not separately resolve plantation forest or primary-vegetation use intensity.

For a cell i and taxonomic group t, BII was calculated by first weighting each component by land-use fractions and then multiplying the two component estimates:

\[
BII_{i,t}=100\left[\sum_l f_{i,l}A_{g(i),l,t}\right]
                 \left[\sum_l f_{i,l}C_{g(i),l,t}\right],
\]

where f(i,l) is the fraction of represented land in class l, and g(i) identifies the cell's AEZ. This expresses BII as a percentage of the reference. The implemented calculation is the product of the two fraction-weighted component sums, rather than the fraction-weighted sum of land-use-specific BII products.

For the taxon-specific models, overall cell BII was the arithmetic mean across the six broad taxonomic groups. AEZ, continent and global summaries were then calculated as land-area-weighted means of cell BII. The full-domain 2015 tables used all 247,616 AEZ-covered terrestrial cells with numerical predictions. Reported numerical estimates were not capped at 100%; normalized responses can exceed the reference value.

The aggregate global-coefficient benchmark used a pooled model without taxon effects. Taxon-specific global results instead used the global model with land-use-by-taxon interactions. These are distinct specifications: comparisons between the pooled global benchmark and taxon-specific AEZ estimates reflect both geographic and taxonomic specification differences. Comparisons intended to isolate the addition of AEZ effects should use the global model retaining taxon effects.

### Assessment of model fit

Model fit was examined using observed-versus-fitted plots, residual plots and normal Q–Q plots, including diagnostics within each AEZ. AIC and BIC were compared between candidate models fitted to the same response and observations. Model-wide marginal and conditional R² summarized fixed-effect and fixed-plus-random variance contributions, respectively. Within-AEZ prediction agreement was summarized separately using 1 − SSE/SST, with SST calculated around the observed mean within that AEZ. We also assessed predictive performance on held-out studies using five folds grouped by publication source. [Held-out validation](validation/README.md)

## Author notes before submission

- **Dataset version:** The record counts above were verified directly from the cached extract. The acquisition script is configured to combine the 2016 release with the November 2022 additions, but the cache has no release/version column establishing its acquisition history. Cite the actual releases once provenance is confirmed; avoid describing 3.2 million or 4.32 million as the size of the unspecified “most recent database.”
- **Reference definition:** Minimally used primary vegetation is a practical reference, not proof of pristine or historically untouched conditions. The current processing does not explicitly filter records by native status.
- **Geographic fallback:** Group support counts distinct Studies within each land-use category and GTAP climate band. The three bands follow [GTAP Table 2](https://ageconsearch.umn.edu/record/283423/files/25.pdf#page=17).
- **Non-estimable predictions:** The full-domain numerical tables retain some urban response predictions flagged as non-estimable. They are provisional numerical summaries. The separate estimability-restricted analysis excludes affected predictions and has a different spatial domain; these versions must not be presented interchangeably. Final methods must state which treatment supports the reported results.
- **Comparability and weighting:** Keep the pooled-global and taxon-specific-global specifications explicit. Equal broad-taxon weighting and the product of fraction-weighted component sums are implementation choices that should be justified. Coefficient uncertainty has not been jointly propagated into the regional BII values.

## Implementation sources checked

- `code/01_config.R`, `code/02_helpers.R`, `code/03_prepare_predicts.R`, `code/04_fit_bii_models.R`, `code/05_project_luh2.R`.
- `code/meeting_models.R`, `code/meeting_analysis.R`, and `run_2015_bii_tables.R`.
- Saved model diagnostics and `output/15_balanced_bray_curtis/07_fit_and_bii_comparison/model_fit_metrics.csv`.
- Raw-record counts from `00_biodiversity_data/predicts/predicts_database_raw.rds`.

Related application: De Palma et al. (2021), [Annual changes in the Biodiversity Intactness Index in tropical and subtropical forest biomes, 2001–2012](https://doi.org/10.1038/s41598-021-98811-1). The current balanced Bray–Curtis implementation is not an exact reproduction of that paper's compositional-similarity metric or pressure specification.
