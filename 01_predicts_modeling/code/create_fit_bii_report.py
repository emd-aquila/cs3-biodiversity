"""Build a readable report from full-data diagnostics and matched-area summaries."""
from pathlib import Path
import os
import csv
import html
import math
import re

ROOT = Path(__file__).resolve().parents[1]
OUT = Path(os.getenv("PREDICTS_OUTPUT_DIR", ROOT / "output/15_balanced_bray_curtis")) / "07_fit_and_bii_comparison"
METHODS = ["Global_taxon", "AEZ8", "AEZ5"]
LABELS = {"Global_taxon": "Global (taxon-specific)", "AEZ8": "AEZ: 8 studies", "AEZ5": "AEZ: 5 studies"}
SCOPES = {"global": "Global", "aez_group": "Climate-group", "aez": "Detailed AEZ", "null": "Intercept + random effects"}
SIX = "Overall_equal_six_taxa"
THREE = "Overall_equal_three_supported_taxa"
COHORTS = {THREE: "Birds, invertebrates and plants", SIX: "All six taxa on common estimable land"}
PAPER = "https://pmc.ncbi.nlm.nih.gov/articles/PMC8511124/"
R2DOC = "https://easystats.github.io/performance/reference/r2_nakagawa.html"
XUDOC = "https://easystats.github.io/performance/reference/r2_xu.html"
AICDOC = "https://stat.ethz.ch/R-manual/R-devel/library/stats/html/AIC.html"


def read(name):
    with (OUT / (name + ".csv")).open() as f:
        return list(csv.DictReader(f))


def num(x):
    return float(x) if x else math.nan


def fmt(x, places=2, multiplier=1):
    n = num(x) * multiplier
    return f"{n:,.{places}f}" if math.isfinite(n) else "Unavailable"


def inline(s):
    s = html.escape(str(s))
    s = re.sub(r"\[([^\]]+)\]\(([^)]+)\)", r'<a href="\2">\1</a>', s)
    s = re.sub(r"\*\*([^*]+)\*\*", r"<strong>\1</strong>", s)
    return re.sub(r"`([^`]+)`", r"<code>\1</code>", s)


md, ht = [], []


def heading(s, level=2):
    md.append("#" * level + " " + s)
    ht.append(f"<h{level}>{inline(s)}</h{level}>")


def paragraph(s, note=False):
    md.append(s)
    ht.append(f'<p class="{"note" if note else ""}">{inline(s)}</p>')


def figure(path, alt):
    md.append(f"![{alt}]({path})")
    ht.append(f'<figure><img src="{html.escape(path)}" alt="{html.escape(alt)}" loading="lazy"></figure>')


def table(headers, rows):
    md.append("\n".join(["| " + " | ".join(headers) + " |", "| " + " | ".join(["---"] * len(headers)) + " |"] +
        ["| " + " | ".join(map(str, row)) + " |" for row in rows]))
    ht.append('<div class="table-wrap"><table><thead><tr>' + ''.join(f"<th>{inline(h)}</th>" for h in headers) +
        '</tr></thead><tbody>' + ''.join('<tr>' + ''.join(f"<td>{inline(x)}</td>" for x in row) + '</tr>' for row in rows) +
        '</tbody></table></div>')


fit = read("model_fit_metrics")
wide = read("bii_method_comparison_wide")
gaps = read("aez_vs_global_differences")
zones = read("fit_metrics_by_aez")
changes = read("bii_temporal_changes_common_area")
heading("Model fit and BII across coefficient methods", 1)
paragraph("Corrected balanced Bray–Curtis · PREDICTS mixed models · LUH2 2015 and SSP2-4.5 2030 · BII values are point estimates.")
heading("What the analysis shows")
paragraph("**AEZ coefficients change regional BII substantially even when the global average barely changes.** AIC favours the detailed AEZ models; BIC favours the smaller global models. Their residuals, especially compositional similarity, do not closely follow a normal distribution. Most explained variance comes from study/site effects, while the fixed effects used for spatial projection explain much less.")
paragraph("**Coverage determines what can be called global.** Birds, invertebrates and plants have estimable predictions throughout AEZ-covered LUH2 land, and their equal-weight comparison is presented first. The all-six-taxon comparison covers only 11.9% of that land when matched across both years. Neither cohort represents all biodiversity or all terrestrial land; fungi is excluded and geography is restricted to the AEZ raster.", True)

heading("1. What AIC, BIC and fixed effects mean")
paragraph(f"AIC (Akaike information criterion) and BIC (Bayesian information criterion) combine likelihood fit with a penalty for model complexity: `AIC = -2 logLik + 2k`; `BIC = -2 logLik + log(n)k`. Lower values are preferred **within a comparison on identical observations, response scale and likelihood convention**. Negative AIC is valid. Neither statistic is a residual, a percentage, or a universal test of adequate fit. [R documentation]({AICDOC}).")
paragraph("Here all three candidate specifications use maximum likelihood, the same observations and the same random-intercept structure within each component. Abundance and composition AIC/BIC cannot be compared to each other. The BIC observation count is lme4's nobs: composition pairs are dependent and are not 571,791 independent studies, so the conventional BIC penalty must be interpreted in that clustered setting.")
paragraph("Fixed effects are shared regression coefficients: intercept, land-use contrasts, taxon contrasts, AEZ or climate-group contrasts, interactions, and composition's geographic-distance term. The reported number counts estimated coefficients, not named predictors or taxa. Seven land-use levels can require six contrasts, and interactions add coefficients. Random effects allow separate study and block/target-site intercepts, modelling local offsets around these shared relationships.")
paragraph("The likelihood parameter count k is the fixed coefficient count plus two random-intercept variances and one residual variance. Rank-deficient design columns were dropped because the observations cannot identify every combination. A dropped column must not be interpreted as evidence for a zero ecological effect; the coefficient estimability audit is retained for projections.")
table(["Component", "Specification", "Observations / studies", "Fixed / dropped", "k", "AIC", "ΔAIC", "BIC", "ΔBIC"], [
    [r["component"], SCOPES[r["scope"]], f'{int(r["n_observations"]):,} / {r["n_studies"]}',
     f'{r["n_fixed_coefficients"]} / {r["n_dropped_columns"]}', r["n_likelihood_parameters"], fmt(r["AIC"]),
     fmt(r["delta_AIC"]), fmt(r["BIC"]), fmt(r["delta_BIC"])] for r in fit if r["scope"] != "null"])
for component in ("abundance", "composition"):
    by_scope = {r["scope"]: r for r in fit if r["component"] == component}
    aez_fit, global_fit = by_scope["aez"], by_scope["global"]
    aic = num(aez_fit["AIC"]) - num(global_fit["AIC"])
    bic = num(aez_fit["BIC"]) - num(global_fit["BIC"])
    paragraph(f"For {component}, detailed AEZ minus global is {aic:+.2f} for AIC and {bic:+.2f} for BIC.")
paragraph("The study thresholds do not change these fits. They select the detailed AEZ, configured climate-group or global response coefficient separately for each land use and response component. Therefore AEZ5 and AEZ8 have no distinct model-level AIC or BIC. Their validity must be assessed through selected coefficient support, uncertainty and prediction performance.")

heading("2. R² and the 2021 paper")
paragraph(f"The [2021 paper]({PAPER}) reports composition R² 0.56 and abundance R² 0.67, citing Xu (2003) and the performance package. Its main text does not name the precise R² statistic. The supplementary PDF could not be retrieved successfully, so the quoted numbers are not assumed to be Nakagawa conditional R². Xu's statistic is included as the closest comparison suggested by those citations; this is an inference, not a confirmed reproduction.")
paragraph(f"[Nakagawa R²]({R2DOC}) partitions model variance. Marginal R² = fixed variance / total variance; conditional R² = (fixed + random variance) / total variance. [performance's Xu R²]({XUDOC}) = `1 - var(conditional residuals) / var(observed response)`. All are calculated on the model's transformed response. In-sample SSE R² is also exported; it can be negative for fixed-only predictions if their squared errors exceed a mean-only prediction.")
table(["Component", "Specification", "Marginal R²", "Conditional R²", "Xu R²", "Paper R²"], [
    [r["component"], SCOPES[r["scope"]], fmt(r["r2_marginal"],3),fmt(r["r2_conditional"],3),
     fmt(r["r2_xu"],3), "0.670" if r["component"]=="abundance" else "0.560"]
    for r in fit if r["scope"] != "null"])
figure("figures/r2_comparison.png", "Fixed and random contributions to R squared")
paragraph("Within each fit, marginal R² describes variance explained by fixed effects. Conditional R² also incorporates fitted study and site or block intercepts. Spatial projections use the fixed effects.")
paragraph(f"The paper covers tropical/subtropical forest biomes and uses asymmetric Jaccard similarity plus population and road pressures. This workflow uses broader geography, balanced Bray-Curtis similarity and land-use coefficients. Its R² benchmark is contextual, not an acceptance threshold. The paper also distinguishes fit from predictive validation. [Study methods]({PAPER}).")
paragraph("These are in-sample fit diagnostics. The held-out analysis compares transfer to new study sources using the same observations for competing models. [Held-out results](../14_heldout_validation/performance_projection_cap.csv)")

heading("3. Residual analysis and fit within each AEZ")
paragraph("[Open the AEZ fit explorer](aez_fit_explorer.html) for side-by-side fixed-only and fixed-plus-random predictions in each AEZ, with within-AEZ SSE R² annotated. The model-wide marginal and conditional R² are labelled separately.")
paragraph("Residual = observed transformed response minus fitted response including random effects. Standardized residuals divide by the model residual SD; these are diagnostic scalings, not leverage-adjusted studentized residuals. Abundance is square-root study-scaled abundance; composition is adjusted-logit similarity. Examine scatter around zero, curvature, changing spread, and departures from the Q-Q line. Normality is an assumption about residuals, not the raw biodiversity observations.")
table(["Component", "Specification", "Residual skew", "Excess kurtosis", "|residual| > 3 SD", "Conditional RMSE", "Study-equal RMSE"], [
    [r["component"], SCOPES[r["scope"]],fmt(r["residual_skewness"]),fmt(r["residual_excess_kurtosis"]),
     fmt(r["proportion_abs_residual_over_3_sigma"],2,100)+"%",fmt(r["conditional_rmse"],3),
     fmt(r["conditional_study_equal_rmse"],3)] for r in fit if r["scope"] != "null"])
paragraph("The table and Q–Q figures show residual tail behavior on each fitted response scale. Compare the conditional RMSEs and the equally weighted study RMSEs for distinct views of the errors.")
figure("figures/composition_qq_overview.png", "Composition residual Q-Q from full-data quantiles")
figure("figures/abundance_qq_overview.png", "Abundance residual Q-Q from full-data quantiles")
paragraph("AEZ13, AEZ17 and AEZ18 have no fitted observations in either component. Several other zones have few studies. Their map predictions use fallback coefficients and cannot be assessed using a within-zone observed fit. Every zone is kept in the diagnostic tables; missing diagnostics are explicitly unavailable.")
table(["Detailed AEZ fit", "AEZ", "Studies", "Conditional RMSE", "Fixed-only SSE R²", "Conditional SSE R²"], [
    [comp,r["aez"],r["n_studies"],fmt(r["conditional_rmse"],3),fmt(r["fixed_r2_sse"],3),fmt(r["conditional_r2_sse"],3)]
    for comp in ["abundance","composition"] for r in sorted(
      [r for r in zones if r["scope"]=="aez" and r["component"]==comp and int(r["n_studies"])>=8],
      key=lambda r:num(r["conditional_rmse"]),reverse=True)[:4]])
paragraph("These rows show the highest conditional errors in each component among AEZs with at least eight studies. The fixed-only SSE R² column shows calibration before adding study and site or block intercepts.")
figure("figures/aez_abundance_residuals_by_aez.png", "Detailed AEZ abundance residuals in each AEZ")
figure("figures/aez_composition_residuals_by_aez.png", "Detailed AEZ composition residuals in each AEZ")
paragraph("The gallery links fixed-only observed/fitted plots, conditional observed/fitted plots, residual plots and normal Q-Q plots for every AEZ and candidate specification. Metrics use all observations; scatterplots use a deterministic sample of at most 1,500 observations per AEZ. Per-AEZ SSE R² assesses calibration inside that AEZ; exported variance R² reuses the model-wide random/residual variances with fixed-prediction variance evaluated within the zone, so it is descriptive and is not an independently fitted AEZ model.")
table(["Model/component", "Fixed observed vs fitted", "Conditional observed vs fitted", "Residuals", "Q-Q"], [
    [f"{SCOPES[scope]} / {comp}",
     f"[Open](figures/{scope}_{comp}_fixed_observed_fitted_by_aez.png)",
     f"[Open](figures/{scope}_{comp}_conditional_observed_fitted_by_aez.png)",
     f"[Open](figures/{scope}_{comp}_residuals_by_aez.png)",
     f"[Open](figures/{scope}_{comp}_qq_by_aez.png)"]
    for scope in ["global","aez_group","aez"] for comp in ["abundance","composition"]])
paragraph("[AEZ metrics](fit_metrics_by_aez.csv) include observation/study counts, RMSE, MAE, mean bias and SSE R² for both prediction types. [Grouped residual summaries](residual_summary_by_group.csv) provide spread and bias by AEZ, pressure class and taxon. [Land-use calibration](observed_fitted_by_aez_landuse.csv) gives observed and fitted group means. These checks do not test residual spatial autocorrelation or resolve omitted pressures and repeated-baseline dependence.")

heading("4. How BII comparisons are calculated")
paragraph("For each cell and taxon, calculate `A = Σ(land fraction × abundance coefficient)` and `C = Σ(land fraction × composition coefficient)`, then `BII = A × C`. The cohort value is the equal-weight average of its taxon-specific BII values. Regional BII is the land-area-weighted mean of cell BII. Multiplying regional mean A by regional mean C, or averaging land-use BII coefficients, would give a different calculation.")
paragraph("Global means the saved global model with land-use-by-taxon effects, not the pooled-all-taxa model. AEZ8 and AEZ5 follow the existing component-specific fallback rules: detailed AEZ when support meets the threshold, otherwise the configured climate group, otherwise global. Support is pooled across taxa for each geography/land-use contrast; taxon_local_studies reports local support separately. A coefficient can be selected even when that taxon has no local observations. The fallback model uses GTAP climate groups: AEZ1–6 tropical, AEZ7–12 temperate and AEZ13–18 boreal.")
paragraph("Only estimable and regular coefficients enter the comparisons. A missing coefficient is irrelevant when its land-use fraction is at most 1e-12; otherwise that cell/taxon is unavailable. Unestimable urban responses for amphibians, reptiles and mammals explain the sharply reduced six-taxon coverage: many 2030 cells have positive urban land fractions. No unavailable coefficient was replaced by a numerical zero or an arbitrary fallback.")
paragraph("For method and year comparisons, a cohort uses the same cells across all three methods and both years, with 2015 land-area weights held fixed. Coverage divides the retained area by the full AEZ-covered terrestrial LUH2 area in the region. Each taxon also gets its own common mask, and method-supported-area summaries are exported separately. Headline values are unbounded response ratios; values above 100% are possible. The cell-capped sensitivity is exported and must not be confused with capping a regional average.")

heading("5. Global BII and change to 2030")
for cohort, label in COHORTS.items():
    heading(label,3)
    rows = [r for r in wide if r["region"]=="Global" and r["taxon_group"]==cohort]
    table(["Year", "Coverage", "Global BII %", "AEZ8 BII %", "AEZ5 BII %", "AEZ8 − global pp", "AEZ5 − global pp"], [
        [r["year"],fmt(r["area_coverage"],1,100)+"%",fmt(r["Global_taxon"],2,100),fmt(r["AEZ8"],2,100),
         fmt(r["AEZ5"],2,100),fmt(r["AEZ8_minus_Global_pp"]),fmt(r["AEZ5_minus_Global_pp"])] for r in rows])
    temporal = [r for r in changes if r["region"]=="Global" and r["taxon_group"]==cohort]
    table(["Method", "2015–2030 change (pp)"],[[LABELS[r["method"]],fmt(r["change_2015_2030_pp"])] for r in temporal])
paragraph("Temporal changes reflect the stated LUH2 scenario and fixed response coefficients. The matched comparison uses 2015 land-area weights for both years.")
heading("Sensitivity to capping cell BII at 100%",3)
cap_rows = [r for r in read("bii_summary_all") if r["taxon_group"]==THREE and r["mask"]=="Common across methods and years" and
    r["year"]=="2015" and r["region"] in ["Global","AEZ15"]]
table(["Region", "Method", "Unbounded BII %", "Cell-capped BII %", "Area with BII > 100%"], [
    [r["region"],LABELS[r["method"]],fmt(r["bii"],2,100),fmt(r["bii_cell_capped"],2,100),
     fmt(r["area_fraction_above_one"],1,100)+"%"] for r in cap_rows])
paragraph("The separate cell-BII cap sensitivity applies after multiplication. All these results already cap relative composition coefficients at 1 before cell scoring.")

heading("6. Continent-level BII")
figure("figures/bii_by_continent_three_taxa.png", "Continent BII for the three taxa with complete coverage")
for cohort, label in COHORTS.items():
    heading(label,3)
    rows = [r for r in wide if r["aggregation"]=="Continent" and r["taxon_group"]==cohort]
    rows.sort(key=lambda r:(r["region"],r["year"]))
    table(["Continent", "Year", "Coverage", "Global %", "AEZ8 %", "AEZ5 %", "AEZ8 − global pp", "AEZ5 − global pp"], [
        [r["region"],r["year"],fmt(r["area_coverage"],1,100)+"%",fmt(r["Global_taxon"],2,100),
         fmt(r["AEZ8"],2,100),fmt(r["AEZ5"],2,100),fmt(r["AEZ8_minus_Global_pp"]),fmt(r["AEZ5_minus_Global_pp"])] for r in rows])
paragraph("Six-taxon continent values describe only their retained cells. South America has 0.48% coverage and Asia 4.71%; those values cannot be treated as representative continental estimates. Use the complete-area three-taxon cohort for broad spatial comparison, while retaining its narrower taxonomic interpretation.",True)

heading("7. AEZ-level BII: where geography matters most")
figure("figures/aez_method_gaps_three_taxa.png", "AEZ-specific minus global BII for the complete-area three-taxon cohort")
figure("figures/bii_by_aez_three_taxa.png", "AEZ BII across all methods and both years for three taxa")
paragraph("The tables rank regional sensitivity through the signed difference from the global taxon fit. The held-out comparisons address prediction accuracy on field data.")
for year in ["2015","2030"]:
    heading(f"Three-taxon AEZ comparisons: {year}",3)
    rows = [r for r in wide if r["aggregation"]=="AEZ" and r["taxon_group"]==THREE and r["year"]==year]
    rows.sort(key=lambda r:int(r["region"][3:]))
    table(["AEZ", "Global %", "AEZ8 %", "AEZ5 %", "AEZ8 − global pp", "AEZ5 − global pp", "AEZ5 − AEZ8 pp"], [
        [r["region"],fmt(r["Global_taxon"],2,100),fmt(r["AEZ8"],2,100),fmt(r["AEZ5"],2,100),
         fmt(r["AEZ8_minus_Global_pp"]),fmt(r["AEZ5_minus_Global_pp"]),fmt(r["AEZ5_minus_AEZ8_pp"])] for r in rows])
paragraph("The area-impact ranking uses absolute cell differences before geographic aggregation, so local increases and decreases both contribute to the regional impact.")
table(["Year", "Method", "Largest area impacts (share of global absolute cell difference)"], [
    [year,LABELS[method],"; ".join(f'{r["region"]}: {fmt(r["global_absolute_impact_share"],1,100)}%' for r in
      sorted([r for r in gaps if r["year"]==year and r["method"]==method and r["taxon_group"]==THREE and r["aggregation"]=="AEZ"],
             key=lambda r:num(r["absolute_cell_impact_pp_km2"]),reverse=True)[:4])]
    for year in ["2015","2030"] for method in ["AEZ8","AEZ5"]])
paragraph("The gap is decomposed exactly into abundance and composition contributions using a symmetric decomposition: abundance contribution = (A_AEZ − A_global) × (C_AEZ + C_global)/2; composition contribution = (C_AEZ − C_global) × (A_AEZ + A_global)/2. These two contributions sum to the BII difference and identify which component drives it without assigning the whole interaction to one component.")
table(["2015 AEZ / method", "BII gap pp", "Abundance pp", "Composition pp"], [
    [f'{r["region"]} / {LABELS[r["method"]]}',fmt(r["difference_pp"]),fmt(r["abundance_contribution_pp"]),fmt(r["composition_contribution_pp"])]
    for r in gaps if r["year"]=="2015" and r["taxon_group"]==THREE and
    ((r["region"]=="AEZ15" and r["method"]=="AEZ8") or (r["region"]=="AEZ9" and r["method"]=="AEZ5"))])
paragraph("[Land-use exposure by coefficient source](coefficient_source_landuse_exposure.csv) shows how much non-reference projected land uses detailed AEZ, climate-group, global or unavailable estimates. [Selected coefficient shifts](selected_vs_global_coefficient_shifts.csv) contains the matching land-use/taxon/component changes, local study counts, source and cluster-robust intervals. Local coefficients borrow information through shared taxon effects, and a five-study threshold does not guarantee reliable taxon-specific evidence. Previous audits flag very low effective degrees of freedom for several coefficients; large BII shifts require that context.")
heading("Six-taxon AEZ coverage and results",3)
figure("figures/aez_common_area_coverage.png", "Six-taxon common area coverage by AEZ")
paragraph("Six-taxon AEZ tables and plots are retained, but the largest gaps sometimes come from very small retained areas: AEZ11 has just 0.21% common coverage and AEZ10 0.84%. Such subsets cannot justify conclusions about their whole AEZ. [Six-taxon BII plot](figures/bii_by_aez.png), [six-taxon method gaps](figures/aez_method_gaps.png) and [all AEZ summary rows](bii_by_aez.csv).")

heading("8. Taxon-specific global BII")
figure("figures/bii_global_by_taxon.png", "Taxon-specific global BII with matched area for each taxon")
rows = [r for r in wide if r["region"]=="Global" and not r["taxon_group"].startswith("Overall_")]
rows.sort(key=lambda r:(r["taxon_group"],r["year"]))
table(["Taxon", "Year", "Coverage", "Global %", "AEZ8 %", "AEZ5 %", "AEZ8 − global pp", "AEZ5 − global pp"], [
    [r["taxon_group"],r["year"],fmt(r["area_coverage"],1,100)+"%",fmt(r["Global_taxon"],2,100),
     fmt(r["AEZ8"],2,100),fmt(r["AEZ5"],2,100),fmt(r["AEZ8_minus_Global_pp"]),fmt(r["AEZ5_minus_Global_pp"])] for r in rows])
paragraph("Birds, invertebrates and plants have 100% AEZ-land coverage, while amphibians, mammals and reptiles have 11.9% on their temporal common masks. Comparisons among methods within a taxon use identical cells; comparisons among taxa may involve different land, so their BII values should not be interpreted as a taxonomic ranking of global intactness. The six-taxon aggregate uses one shared mask and is consequently not the arithmetic mean of these differently masked taxon-global rows.")

heading("9. Assessment and next decision")
paragraph("A region contributes most to the absolute spatial difference when large coefficient shifts coincide with substantial land-use exposure. The area-weighted rankings above show the corrected results.")
paragraph("The regional differences have no propagated BII uncertainty intervals. Study-held-out prediction and coefficient-level uncertainty are available separately. [Held-out results](../14_heldout_validation/performance_projection_cap.csv) · [Response uncertainty](../05_uncertainty/summary.md)")

heading("Reproducibility and files")
paragraph("Run `Rscript --vanilla 01_predicts_modeling/run_fit_and_bii_comparison.R` from the repository root. Stages `diagnostics`, `projection` and `figures` can be run separately. The corrected model bundle and coefficient exports are the inputs.")
table(["File", "Use"], [
    ["[Model metrics](model_fit_metrics.csv)","AIC/BIC, parameter counts, three R² definitions, residual shapes and fit errors"],
    ["[AEZ fit metrics](fit_metrics_by_aez.csv)","Global/group/AEZ fit evaluated within each zone, including absent zones"],
    ["[AEZ BII](bii_by_aez.csv)","Both cohorts, both years, common and supported-area summaries"],
    ["[Continent BII](bii_by_continent.csv)","Both cohorts, both years and regional coverage"],
    ["[Taxon BII](bii_global_by_taxon.csv)","Taxon-specific global summaries with matched land and coverage"],
    ["[Method comparison](bii_method_comparison_wide.csv)","Side-by-side BII and gaps for every geography and taxon/cohort"],
    ["[Temporal change](bii_temporal_changes_common_area.csv)","2015/2030 changes on fixed cells and baseline weights"],
    ["[Regional gap attribution](aez_vs_global_differences.csv)","Signed/absolute differences, ranks, area impact and component contributions"],
    ["[Input manifest](input_manifest.csv)","Inputs, file sizes and modification times"],
    ["[Validation](validation.md)","Numerical checks and practical limits"]])
css = """body{font:16px/1.6 system-ui,sans-serif;color:#243640;background:#f4f7f8;margin:0}main{max-width:1140px;margin:auto;padding:36px;background:white}h1{font-size:34px;line-height:1.2}h2{margin-top:48px;border-top:1px solid #dce5e8;padding-top:24px}h3{margin-top:30px}a{color:#007482}code{background:#edf2f4;padding:2px 5px;border-radius:3px;font-size:.87em}table{border-collapse:collapse;width:100%;font-size:14px}th,td{text-align:left;padding:9px 10px;border-bottom:1px solid #dce5e8}th{background:#edf3f4;position:sticky;top:0}tr:nth-child(even){background:#f8fafb}.table-wrap{overflow:auto;margin:20px 0}.note{background:#fff3da;border-left:4px solid #d17c21;padding:16px}img{max-width:100%;height:auto}figure{margin:26px 0}@media(max-width:700px){main{padding:18px}h1{font-size:28px}}"""
(OUT / "report.md").write_text("\n\n".join(md) + "\n")
(OUT / "report.html").write_text('<!doctype html><html lang="en"><head><meta charset="utf-8">'
    '<meta name="viewport" content="width=device-width,initial-scale=1"><title>Model fit and BII comparisons</title>'
    f'<style>{css}</style></head><body><main>'+"\n".join(ht)+'</main></body></html>')
print(OUT / "report.html")
