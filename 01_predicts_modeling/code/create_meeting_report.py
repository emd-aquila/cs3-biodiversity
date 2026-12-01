"""Build the meeting report from saved analytical outputs (Python standard library)."""
from pathlib import Path
import csv
import hashlib
import html
import math
import os
import re
import statistics

ROOT = Path(__file__).resolve().parents[1]
OUT = Path(os.getenv("PREDICTS_OUTPUT_DIR", ROOT / "output/15_balanced_bray_curtis")) / "06_meeting_followup"


def read(name):
    with (OUT / f"{name}.csv").open() as f:
        return list(csv.DictReader(f))


def num(x):
    return float(x) if x else math.nan


def pct(x):
    return f"{100 * num(x):.2f}%"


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
    ht.append(f'<figure><img src="{path}" alt="{html.escape(alt)}" loading="lazy"></figure>')


def table(headers, rows):
    md.append("\n".join(["| " + " | ".join(headers) + " |", "| " + " | ".join(["---"] * len(headers)) + " |"] +
                        ["| " + " | ".join(map(str, row)) + " |" for row in rows]))
    ht.append('<div class="table-wrap"><table><thead><tr>' +
              "".join(f"<th>{inline(h)}</th>" for h in headers) + "</tr></thead><tbody>" +
              "".join("<tr>" + "".join(f"<td>{inline(x)}</td>" for x in row) + "</tr>" for row in rows) +
              "</tbody></table></div>")


heading("Confidence intervals, global coefficients and 2015 BII", 1)
paragraph("PREDICTS and LUH2 results using the corrected balanced Bray–Curtis similarity. BII is shown as a percentage of the primary-minimal reference.")

heading("1. Confidence intervals: smallest enclosing percentage bucket")
figure("ci_buckets_unique.png", "CI extent by component, comparing eight-study and five-study selection thresholds")
paragraph("For coefficient b with 95% CI [L, U], the plotted extent is **100 × max(|L/b − 1|, |U/b − 1|)**. An estimate of 0.80 with CI [0.60, 1.20] needs ±50% and enters the 25–50% bucket. Exact boundaries enter the smaller bucket. These are intervals around response-scale coefficients normalized to primary-minimal habitat, not intervals around the model's regression parameters.")
paragraph("The main figure counts each distinct selected model/geography/land-use/taxon coefficient once. A climate or global fallback used in several AEZs is therefore counted once. The [all-AEZ figure](ci_buckets_all_aez.png) instead counts every selected AEZ entry (648 non-reference entries per component and threshold). Fixed reference coefficients of 1 are excluded. Neither set of counts represents independent observations.")
counts = read("ci_bucket_counts")
rows = []
for comp, label in [("abundance", "Abundance"), ("composition", "Composition")]:
    for threshold in ["8", "5"]:
        z = {r["bucket"]: int(r["n"]) for r in counts if r["counting"] == "Unique selected estimates" and r["component"] == comp and r["threshold"] == threshold}
        valid = sum(n for b, n in z.items() if b != "Unavailable")
        wide = sum(z.get(b, 0) for b in ["100-200%", "200-500%", ">500%"])
        rows.append([label, threshold, valid, z.get("Unavailable", 0), f"{wide} ({100 * wide / valid:.1f}%)"])
table(["Component", "Study threshold", "Available intervals", "Unavailable", "Extent >100%"], rows)
paragraph("The five-study rule allows more local coefficients. The table counts available intervals and wide intervals for each component and threshold. [Counts](ci_bucket_table.csv) · [Every assignment and degrees of freedom](ci_bucket_assignments.csv)")

heading("2. One global coefficient set")
paragraph("The pooled abundance and composition models each use one land-use response set across taxa and AEZs. The abundance fit uses square-root scaled abundance and study and block intercepts. The corrected composition fit uses adjusted-logit balanced Bray–Curtis similarity, log geographic distance, and study and target-site intercepts. Both pooled models use maximum likelihood.")
pooled = {r["pressure_class"]: r for r in read("global_pooled_coefficients")}
classes = [("primary_minimal", "Primary, minimal use"), ("primary_other", "Other primary"), ("secondary", "Secondary"), ("plantation", "Plantation"), ("cropland", "Cropland"), ("pasture", "Pasture"), ("urban", "Urban")]
rows = []
for code, label in classes:
    r = pooled[code]
    vals = []
    for comp in ["abundance", "composition"]:
        vals.append("1.000 (reference)" if code == "primary_minimal" else f"{num(r['ratio_' + comp]):.3f} [{num(r['cluster_lower95_' + comp]):.3f}, {num(r['cluster_upper95_' + comp]):.3f}]")
    rows.append([label, *vals])
table(["Land use", "Relative abundance [95% CI]", "Relative composition [95% CI]"], rows)
paragraph("These are back-transformed, reference-normalized response coefficients. Confidence intervals use study-clustered CR2 covariance and a log-ratio delta method with small-sample t critical values. Prediction omits random effects and fixes log10 geographic distance at 0, matching the current workflow. All pooled coefficients are estimable; the fits are nonsingular and report no convergence messages. Scaled-gradient diagnostics were unavailable in the cached optimizer output. [Response coefficients](global_pooled_coefficients.csv) · [Fixed-effect parameters](global_fixed_effects.csv) · [Diagnostics](global_model_diagnostics.csv)")
paragraph("The tutorial sensitivity fits the same cohort with REML and the adjustment in car::logit. Both versions use the corrected balanced Bray–Curtis similarity. [Coefficient comparison](pooled_vs_published_tutorial_coefficients.csv)")

heading("3. LUH2 2015: global and AEZ coefficients")
paragraph("All our projections use the locally stored LUH2 v2h historical 2015 quarter-degree states and the existing crosswalk. Primary forest/nonforest maps to primary-minimal; secondary forest/nonforest to secondary; five crop classes to cropland; managed pasture/rangeland to pasture; urban to urban. LUH2 has no separate other-primary or plantation fraction in this crosswalk. Fractions are normalized over these terrestrial states, and summaries use cell area × terrestrial fraction.")
paragraph("For each cell and taxon, BII is the product of fraction-weighted abundance and fraction-weighted composition. Projected relative similarity is capped at 1. The taxon-interaction methods average the six taxon BII estimates equally, and the pooled model uses a single set of responses.")
core = read("bii_2015_core_comparison")
global_rows = {r["method"]: r for r in core if r["region"] == "Global"}
methods = [("AEZ8", "AEZ, ≥8 studies"), ("AEZ5", "AEZ, ≥5 studies"), ("Global_taxon", "Global, retaining taxon interactions"), ("Global_pooled", "Global, one pooled set"), ("Tutorial", "Global, tutorial specification")]
table(["Model", "Full-grid numerical BII", "BII on common estimable area"], [[label, pct(global_rows[key]["full_grid_numerical_bii"]) + (" *" if key in ["AEZ8", "AEZ5", "Global_taxon"] else ""), pct(global_rows[key]["common_estimable_area_bii"])] for key, label in methods])
paragraph(f"The asterisked full-grid methods retain numerical predictions flagged as nonestimable, principally for urban land. The shared estimable area covers **{pct(global_rows['AEZ8']['common_area_coverage'])}** of the AEZ-covered LUH2 area. The scored-area comparison uses the same cells for every model.", note=True)
paragraph("The full-grid pooled regression covers the whole AEZ domain. The shared-area estimates above isolate coefficient differences on identical coverage. Coefficient confidence intervals do not propagate joint uncertainty through the BII projections.")
figure("bii_2015_comparison_table.png", "Continental and global BII on a common estimable area, with regional coverage")
paragraph("The tables also show a separate sensitivity limited to birds, invertebrates and plants. [Controlled comparison](bii_2015_core_comparison.csv) · [All masks and taxon sensitivities](bii_2015_comparisons.csv)")

heading("4. Published BII benchmarks and coefficients")
paragraph("The supplied papers use different observation sets, pressure variables, similarity measures and weighting. Sharing a target year or the LUH2 family does not isolate the effect of AEZ coefficients. The first controlled comparison is therefore the one above; the following numbers provide external context.")
bench = read("published_bii_benchmarks")
table(["Source", "Estimate year", "BII", "Interpretation"], [[f"[{r['source']}]({r['url']})", r["estimate_year"], pct(r["bii"]), r["scope"] + "; " + r["comparability"]] for r in bench])
paragraph("[Newbold et al. (2016)](https://doi.org/10.1126/science.aaf2201) reported 84.6% (95% CI 82.2–91.6) for **2005**, using downscaled LUH1-era harmonized land use, land-use intensity, population and road pressures, and asymmetric Jaccard composition. It is useful historical context, not a 2015 validation target. Its abundance model also differs from this project's square-root model.")
paragraph("The [Hill et al. (2018) preprint](https://doi.org/10.1101/311787) reports 78.5% for LUH2 in 2015, using additional pressures, asymmetric Jaccard similarity and net-primary-productivity weighting.")
paragraph("[Tudge et al. (2025)](https://doi.org/10.1111/1365-2664.14695) confirms use of **LUH2 v2h for 2015**. Its 69.93% starting BII applies only to land with estimated biomass yield ≥5 tonnes dry matter per hectare per year. Its abundance model includes natural vegetation around sites; its balanced-Bray composition model includes geographic/environmental distance and reference/target-site structure. A matched suitable-land mask and its additional predictors would be needed for a direct numerical replication. The accessible material did not yield a complete machine-readable coefficient set for that replication.")
paragraph("The [NHM BTE release](https://data.nhm.ac.uk/dataset/bii-bte) gives **77.04%** for 2015 in SSP2–4.5. All five 2015 scenario values range from 77.0155% to 77.0399%; that is scenario spread, not a confidence interval. The portal marks this release deprecated. The separate [NHM v2.1.1 release](https://data.nhm.ac.uk/dataset/bii-developed-by-nhm-v2-1-1-limited-release) yields **59.85%** when I calculate an area-weighted mean of its native 2015 raster. This is a new raster summary, not a quoted paper estimate. The portal metadata inspected does not establish that either NHM release used exactly our LUH2 inputs.")
paragraph("Native NHM raster and LUH2 shared-area estimates use different masks. The matched comparison values are tabulated alongside the standalone raster estimates. [Common-area comparisons](bii_2015_comparisons.csv)")
heading("Continental context", 3)
context = read("continental_bii_context_table")
table(["Region", "Pooled global", "AEZ8 *", "AEZ5 *", "NHM BTE", "NHM v2.1.1"], [[r["region"], *[pct(r[k]) for k in ["Global_pooled", "AEZ8", "AEZ5", "NHM_BTE", "NHM_v211_native"]]] for r in context])
paragraph("These are each method's full-domain numerical summaries, unlike the controlled figure above. The AEZ asterisk retains the nonestimability limitation. NHM BTE uses its published regional definitions; our continent summaries and the native v2.1.1 summaries use Natural Earth. Americas combines North/South America. These masks and region definitions are not identical. [Download table](continental_bii_context_table.csv)")
heading("Published composition coefficients", 3)
paragraph("The [Newbold 2016 data release](https://doi.org/10.5519/0073893) does publish abundance-based Jaccard composition coefficients. The table compares them with our pooled balanced-Bray ratios. Newbold's reference is all primary vegetation; ours is primary-minimal. Their primary coefficient of 1 is therefore a different reference definition.")
cmp = read("newbold2016_composition_comparison")
table(["Land use", "Our balanced-Bray ratio", "Newbold JaccardAB ratio", "Difference"], [[r["pressure_class"].replace("_", " "), f"{num(r['our_composition']):.3f}", f"{num(r['newbold_composition']):.3f}", f"{num(r['difference']):+.3f}"] for r in cmp if r["pressure_class"] != "primary_minimal"])
paragraph("The fitted composition ratios in this table are on the inference scale. Projected similarity caps each ratio at 1. [Comparison with our intervals](newbold2016_composition_comparison.csv)")

heading("5. Five versus eight studies and tropical AEZs")
paragraph("The support definition is unchanged: count studies with the relevant within-study land-use contrast, pooled across taxa; choose the AEZ response if support reaches the threshold, otherwise the configured climate group, then the global fallback. Five versus eight changes coefficient selection, not the observations used to refit each candidate model. Taxon-specific support remains in the audit, so a selected AEZ coefficient may have zero local observations of that taxon.")
support = read("threshold_support_summary")
table(["Component", "Direct AEZ entries at 8 studies", "Direct AEZ entries at 5 studies", "Nonestimable among direct entries at 5"], [[label, next(r["coefficients"] for r in support if r["threshold"] == "8" and r["component"] == comp and r["scope"] == "aez"), next(r["coefficients"] for r in support if r["threshold"] == "5" and r["component"] == comp and r["scope"] == "aez"), next(int(r["coefficients"]) - int(r["estimable"]) for r in support if r["threshold"] == "5" and r["component"] == comp and r["scope"] == "aez")] for comp, label in [("abundance", "Abundance"), ("composition", "Composition")]])
paragraph("The tropical sensitivity analysis tests the directional hypotheses recorded before fitting the models. [Ecological expectations](../../../input/literature/ecological_expectations.md)")
paragraph("The broader-group models use the GTAP climate bands of AEZ1–6 tropical, AEZ7–12 temperate and AEZ13–18 boreal. The separate two-group sensitivity combines the temperate and boreal zones. [GTAP definitions, Table 2](https://ageconsearch.umn.edu/record/283423/files/25.pdf#page=17) [Climate-label audit](aez_climate_label_audit.csv)", note=True)
eco = read("gtap_tropical_non_tropical_contrasts")
rows = []
for comp, label in [("abundance", "Abundance"), ("composition", "Composition")]:
    for code, name in classes:
        if code == "primary_minimal":
            continue
        z = [r for r in eco if r["component"] == comp and r["pressure_class"] == code and math.isfinite(num(r["tropical_over_non_tropical"]))]
        vals = [num(r["tropical_over_non_tropical"]) for r in z]
        rows.append([label, name, f"{sum(x < 1 for x in vals)}/{len(vals)}", f"{statistics.median(vals):.3f}", sum(r["conclusion"] in ("Tropical lower", "Tropical higher") for r in z)])
table(["Component", "Land use", "Taxa with lower tropical point estimate", "Median tropical/non-tropical ratio", "Supported at 5%"], rows)
paragraph(f"The Holm adjustment covers the 72 planned land-use, taxon and component comparisons. {sum(r['conclusion'] in ('Tropical lower', 'Tropical higher') for r in eco)} comparisons excluded equality after adjustment. Shared interaction terms also mean that multiple taxa can reflect the same estimated land-use contrast.")
paragraph("The five- and eight-study rules are sensitivity analyses. See the held-out tests for the predictive comparison with global pooling. [Held-out results](../14_heldout_validation/performance.csv)")
figure("aez_abundance_5.png", "Abundance coefficients by AEZ, taxon and land use at the five-study threshold")
figure("aez_composition_5.png", "Compositional coefficients by AEZ, taxon and land use at the five-study threshold")
paragraph("The figures distinguish direct AEZ estimates from repeated fallback estimates and unavailable predictions. The dividing lines mark the GTAP climate groups used for coefficient selection. [Eight-study abundance](aez_abundance_8.png) · [Eight-study composition](aez_composition_8.png) · [All selected coefficients and support](selected_coefficients_5_vs_8.csv) · [Tropical contrasts and intervals](gtap_tropical_non_tropical_contrasts.csv)")

heading("6. Does one reference site force maximum composition to one?")
paragraph("**Raw pairwise similarity is bounded by one, but the normalized compositional coefficient need not be.** Balanced-Bray similarity lies between zero and one regardless of how many references are selected. A site compared with itself is one; the current pipeline excludes self-pairs, so the observed maximum need not reach one.")
paragraph("The BII coefficient is a ratio: predicted similarity of a target to primary-minimal habitat divided by predicted similarity between primary-minimal sites. That denominator can be less than one. For example, 0.90 / 0.80 = **1.125**, even though both raw similarities are bounded by one. Choosing one reference per study does not remove this normalization effect.")
paragraph("If other primary-minimal sites remain as targets, they can still estimate the reference-to-reference baseline. If only a single primary-minimal site is retained in each study and self-pairs are excluded, the primary-to-primary baseline can disappear, leaving its coefficient unidentifiable. Adding artificial self-pairs would change the target being estimated. Also, balanced Bray can equal one under pure nested abundance loss: reference (10, 10) versus target (10, 0) has no balanced replacement and hence balanced-Bray similarity one. The abundance component records the loss. Therefore neither one reference nor a raw upper bound justifies automatically capping the normalized coefficient at one.")

heading("Reproduction and validation")
paragraph("Run `Rscript --vanilla 01_predicts_modeling/run_meeting_followup.R all` after rebuilding the prepared cohort and model bundle. The follow-up outputs and caches use the corrected release directories by default.")
paragraph("The verification checks the coefficient calculations, shared projection masks, independent uncertainty estimates and external comparison data. [Validation](validation.md) · [R session](session_info.txt) · [Input fingerprints](input_fingerprints.csv)")
paragraph("The GeoTIFFs store BII as a ratio to the primary-minimal reference with relative similarity capped at 1. [AEZ8](bii_2015_AEZ8.tif) · [AEZ5](bii_2015_AEZ5.tif) · [Global pooled](bii_2015_Global_pooled.tif) · [Global taxon](bii_2015_Global_taxon.tif) · [Tutorial](bii_2015_Tutorial.tif)")

OUT.joinpath("report.md").write_text("\n\n".join(md) + "\n")
css = """
:root { color-scheme: light; --ink:#18333d; --muted:#50646b; --line:#dce6e8; --accent:#147d92; }
* { box-sizing:border-box; } body { margin:0; background:#f4f7f7; color:var(--ink); font:16px/1.65 system-ui,-apple-system,sans-serif; }
main { max-width:1200px; margin:32px auto; padding:40px 52px; background:white; border-top:6px solid var(--accent); }
h1 { font-size:34px; line-height:1.2; margin:0 0 18px; max-width:850px; } h2 { font-size:25px; margin:48px 0 16px; padding-top:16px; border-top:1px solid var(--line); line-height:1.3; } h3 { margin-top:32px; font-size:19px; }
p { margin:15px 0; max-width:1050px; } a { color:#086d85; text-underline-offset:3px; } figure { margin:24px 0; } img { width:100%; height:auto; display:block; }
.table-wrap { overflow:auto; margin:24px 0; } table { border-collapse:collapse; width:100%; font-size:14px; } th { background:#e9f2f4; text-align:left; color:#163b46; vertical-align:bottom; } th,td { padding:11px 12px; border-bottom:1px solid var(--line); } td { vertical-align:top; font-variant-numeric:tabular-nums; } tr:nth-child(even) td { background:#f8fafb; }
.note { border-left:4px solid #d37b32; padding:14px 20px; background:#fff7ed; } code { font-size:0.88em; overflow-wrap:anywhere; background:#edf3f4; padding:2px 4px; border-radius:3px; }
@media(max-width:760px) { main { margin:0; padding:28px 20px; } h1 { font-size:28px; } h2 { font-size:22px; } }
@media print { body { background:white; } main { margin:0; padding:0; max-width:none; } table,figure,.note { break-inside:avoid; } h2,h3 { break-after:avoid; } }
"""
OUT.joinpath("report.html").write_text('<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>2015 BII meeting follow-up</title><style>' + css + '</style></head><body><main>' + "\n".join(ht) + '</main></body></html>\n')

# Extend the analysis-stage provenance manifest to cover the finished deliverable.
paths = {Path(r["file"]) if Path(r["file"]).is_absolute() else ROOT / r["file"] for r in read("input_fingerprints")}
paths.update(ROOT.glob("code/*meeting*"))
paths.update([ROOT / "run_meeting_followup.R", ROOT / "input/literature/newbold2016_jaccard_api.json", ROOT / "input/literature/ecological_expectations.md"])
paths.update(OUT.glob("*.csv"))
paths.discard(OUT / "input_fingerprints.csv")
with OUT.joinpath("input_fingerprints.csv").open("w") as f:
    writer = csv.writer(f)
    writer.writerow(["file", "md5"])
    for path in sorted(paths):
        if path.is_file():
            writer.writerow([str(path), hashlib.md5(path.read_bytes()).hexdigest()])
print(f"Built {OUT / 'report.html'} and report.md")
