"""Explain the fitted mixed models and show paired full-metric AEZ fit plots."""
from pathlib import Path
import csv
import html
import json
import os

ROOT = Path(__file__).resolve().parents[1]
OUT = Path(os.getenv("PREDICTS_OUTPUT_DIR", ROOT / "output/15_balanced_bray_curtis")) / "07_fit_and_bii_comparison"
with (OUT / "model_fit_metrics.csv").open() as f:
    fits = [r for r in csv.DictReader(f) if r["scope"] != "null"]
with (OUT / "fit_metrics_by_aez.csv").open() as f:
    zones = [r for r in csv.DictReader(f) if r["scope"] == "aez"]

def table(headers, rows):
    return '<div class="scroll"><table><tr>' + ''.join(f'<th>{html.escape(h)}</th>' for h in headers) + '</tr>' + ''.join(
        '<tr>' + ''.join(f'<td>{html.escape(str(v))}</td>' for v in row) + '</tr>' for row in rows) + '</table></div>'

model_table = table(["Specification", "Response", "Fixed coefficients", "Dropped columns", "Marginal R²", "Conditional R²"], [
    [{"global": "Global with taxon effects", "aez_group": "Climate-group", "aez": "Detailed AEZ"}[r["scope"]],
     r["component"], r["n_fixed_coefficients"], r["n_dropped_columns"],
     f'{float(r["r2_marginal"]):.3f}', f'{float(r["r2_conditional"]):.3f}'] for r in fits])
zone_table = table(["AEZ", "Response", "Observations", "Studies", "Fixed-only SSE R²", "Fixed + random SSE R²"], [
    [r["aez"], r["component"], r["n_observations"], r["n_studies"],
     f'{float(r["fixed_r2_sse"]):.3f}' if r["fixed_r2_sse"] else "Unavailable",
     f'{float(r["conditional_r2_sse"]):.3f}' if r["conditional_r2_sse"] else "Unavailable"]
    for r in sorted(zones, key=lambda r: (int(r["aez"][3:]), r["component"]))])
options = ''.join(f'<option value="AEZ{i}" {"selected" if i == 10 else ""}>AEZ{i}</option>' for i in range(1, 19))
document = '''<!doctype html><html lang="en"><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>AEZ model fit explorer</title>
<style>body{font:17px/1.6 system-ui,sans-serif;color:#203b43;background:#f7f9f8;margin:0}main{max-width:1150px;margin:auto;padding:28px}
h1,h2{line-height:1.2}a{color:#006e77}figure{margin:20px 0}img{width:100%;background:white;border:1px solid #d9e1df}
select{font:inherit;padding:8px}table{border-collapse:collapse;background:white;width:100%;font-size:15px}th,td{padding:9px;text-align:left;border-bottom:1px solid #d9e1df;white-space:nowrap}
.scroll{overflow:auto}.note{background:#e5f1ed;padding:16px;border-left:4px solid #007e87}code{font-size:.9em}button{font:inherit;padding:8px;cursor:pointer}
</style><main><h1>What the AEZ models fit</h1>
<p>Each response has one detailed AEZ model fitted across all available AEZs. The plots below inspect its predictions within each AEZ; they do not refit a separate model for each zone.</p>
<h2>Fixed and random effects</h2>
<p><strong>Fixed effects:</strong> land-use/pressure class, taxon group, AEZ, land-use × taxon interactions and land-use × AEZ interactions. Composition also includes log10 geographic distance between the paired sites. The interactions allow land-use responses to differ by taxon and by AEZ; there is no three-way land-use × AEZ × taxon interaction.</p>
<p><strong>Random effects:</strong> abundance has a study intercept and a sampling-block intercept; composition has a study intercept and a target-site intercept. Block and site identifiers include the study identifier. These terms allow study/block/site baselines to differ, with their estimated offsets shrunk toward zero. There are no random slopes, and AEZ is not a random effect.</p>
<pre class="scroll"><code>Abundance:
sqrt_relative_abundance ~ pressure_class * aez + pressure_class * taxon_group
                          + (1 | study_id) + (1 | block_id)

Composition:
logit_similarity ~ pressure_class * aez + pressure_class * taxon_group
                   + log10_geographic_distance
                   + (1 | study_id) + (1 | target_site_id)</code></pre>
<p>The global taxon model pools across AEZs. The climate-group model uses the configured AEZ groups. The pooled global model used for the aggregate BII tables also pools across taxa.</p>
<h2>What the fixed-effect count means</h2>
<p>The count is the number of retained regression coefficients, including the intercept, category contrasts and interactions—not the number of named predictors or studies. For example, a seven-category land-use variable normally contributes six contrasts plus an intercept. More coefficients permit more flexible responses but require adequate coverage of the combinations being estimated.</p>
MODEL_TABLE
<p>Some proposed columns cannot be estimated separately because the fitted design is rank deficient; lme4 drops them. Empty combinations and confounded predictors can cause this. A finite predicted value for an unsupported combination does not establish that its ecological contrast is estimable.</p>
<p>The number of studies in an AEZ affects independent support and precision, not the fixed-effect count directly. Additional studies add random-intercept levels, not fixed study coefficients. The 8- and 5-study thresholds select between already fitted AEZ, group and global coefficients after fitting. They do not create separate fits or separate R² values. The thresholds use support for the relevant land-use contrast, which is not simply the total study count printed on a plot.</p>
<h2>Two different meanings of R²</h2>
<p><strong>Whole-model Nakagawa R²:</strong> marginal R² = fixed-prediction variance / total model variance; conditional R² = (fixed-prediction variance + random-effect variance) / total model variance. The denominator also includes residual variance. These describe the variance decomposition on the transformed response scale.</p>
<p>For the detailed AEZ models, the fixed / random / residual shares are approximately <strong>7.0% / 50.6% / 42.3%</strong> for abundance and <strong>8.9% / 56.2% / 34.9%</strong> for composition. The random share is the conditional-minus-marginal difference within the same fitted model. It is not a causal attribution or the result of removing random effects and refitting.</p>
<p>Much of the modelled variation is therefore between studies, blocks or sites after accounting for fixed predictors. Study design, sampling and unmeasured ecological conditions could contribute; this decomposition cannot identify their causes. Land-use effects can still be informative despite low marginal R². Conditional fits benefit from knowing which study/site an observation belongs to, so a high conditional R² does not establish accurate BII projections at new locations. The BII coefficients use fixed-effect predictions with random intercepts set to zero.</p>
<p><strong>Within-AEZ SSE R² on the plots:</strong> 1 − Σ(observed − fitted)² / Σ(observed − AEZ observed mean)², using all fitted observations in that AEZ. We calculate it once for fixed-only predictions and once including fitted random intercepts. A value of 1 is perfect agreement; 0 matches the squared error of the AEZ mean; a negative value is worse than that benchmark. This statistic can be negative even when model-wide marginal Nakagawa R² is positive because they answer different questions.</p>
<h2>Inspect an AEZ</h2>
<p class="note">These are in-sample diagnostics of the fitted biodiversity responses, not validation against observed tile-level BII. Points are sampled to at most 1,500 per AEZ; R² and study counts use the full fitted data. Composition observations are site pairs, often sharing studies and sites. High pair counts do not imply equally many independent replicates. Neither R² supplies uncertainty or a held-out accuracy estimate.</p>
<label for="zone">AEZ: </label><select id="zone">OPTIONS</select>
<p id="support" aria-live="polite"></p>
<figure><a id="ab-link" href="figures/detail_AEZ10_abundance.png"><img id="ab" src="figures/detail_AEZ10_abundance.png" alt="AEZ10 abundance, fixed and random predictions"></a></figure>
<figure><a id="cs-link" href="figures/detail_AEZ10_composition.png"><img id="cs" src="figures/detail_AEZ10_composition.png" alt="AEZ10 composition, fixed and random predictions"></a></figure>
<p>Points should lie near the diagonal, without systematic displacement or changing spread. Vertical bands in fixed-only abundance predictions are expected because the predictors are categorical. Click a plot to open it at full resolution. AEZ13, AEZ17 and AEZ18 have no fitted observations for either response; AEZ1 also has no composition data. Sparse zones can have high R² with very little independent support.</p>
<details><summary>All within-AEZ R² and study counts</summary>ZONE_TABLE</details>
<p>To assess transfer to new studies, the next validation step is to hold out entire studies and compare fixed-effect predictions on the same held-out observations. Randomly splitting site-pair rows would allow information from the same studies/sites into training and evaluation.</p>
<p><a href="report.html">Full diagnostics, residual and Q–Q plots</a> · <a href="fit_metrics_by_aez.csv">Download AEZ metrics</a> · <a href="model_fit_metrics.csv">Download model metrics</a></p>
<p>Definitions: <a href="https://easystats.github.io/performance/reference/r2_nakagawa.html">Nakagawa R² documentation</a>; <a href="https://lme4.github.io/lme4/reference/lmer.html">lme4 formulas and rank deficiency</a>; <a href="https://lme4.github.io/lme4/reference/predict.merMod.html">fixed versus random-effect predictions</a>.</p>
</main><script>
const data = ZONE_DATA;
function update(){const zone=document.querySelector('#zone').value;
for(const [id,component] of [['ab','abundance'],['cs','composition']]){
const path=`figures/detail_${zone}_${component}.png`;
document.getElementById(id).src=path;document.getElementById(id).alt=`${zone} ${component}: fixed-only and fixed plus random predictions`;
document.getElementById(id+'-link').href=path;}
document.getElementById('support').textContent=data.filter(r=>r.aez===zone).map(r=>`${r.component}: ${Number(r.n_observations).toLocaleString()} observations, ${r.n_studies} studies`).join(' · ');}
document.querySelector('#zone').addEventListener('change',update);update();
</script></html>'''
document = document.replace('MODEL_TABLE', model_table).replace('ZONE_TABLE', zone_table).replace('OPTIONS', options).replace('ZONE_DATA', json.dumps(zones))
for i in range(1, 19):
    for component in ("abundance", "composition"):
        assert (OUT / f"figures/detail_AEZ{i}_{component}.png").is_file()
(OUT / "aez_fit_explorer.html").write_text(document)
print("Wrote", OUT / "aez_fit_explorer.html")
