"""Copyable research tables and typed workbook inputs from saved numerical results."""
from pathlib import Path
import csv
import hashlib
import html
import json
import math
import os

ROOT = Path(__file__).resolve().parents[1]
OUTPUT = Path(os.getenv("PREDICTS_OUTPUT_DIR", ROOT / "output/15_balanced_bray_curtis"))
CAP = OUTPUT / "09_2015_bii_composition_capped"
DELTA = OUTPUT / "delta"
FIT = OUTPUT / "07_fit_and_bii_comparison"
R2 = OUTPUT / "10_aez_r2_tables"
R2.mkdir(parents=True, exist_ok=True)
SECTIONS = [("Global BII", "global_bii"), ("Taxon-specific global BII", "taxon_specific_global_bii"),
            ("Continent-level BII", "continent_bii"), ("AEZ-level BII", "aez_bii")]


def read_table(path):
    with path.open(newline="") as f:
        rows = list(csv.reader(f))
    return rows[0], rows[1:]


def write_table(path, headers, rows, delimiter=","):
    with path.open("w", newline="") as f:
        csv.writer(f, delimiter=delimiter).writerows([headers, *rows])


def render_table(headers, rows):
    return ("<div class='table-wrap'><table><thead><tr>" +
            "".join(f"<th>{html.escape(h)}</th>" for h in headers) + "</tr></thead><tbody>" +
            "".join("<tr>" + "".join(f"<td>{html.escape(str(v))}</td>" for v in row) +
                    "</tr>" for row in rows) + "</tbody></table></div>")


def markdown_table(headers, rows):
    return "\n".join("| " + " | ".join(str(v) for v in row) + " |" for row in
                     [headers, ["---"] * len(headers), *rows])


CSS = """body{font:16px/1.5 Arial,sans-serif;color:#243547;background:#f3f5f8;margin:0}
main{max-width:1200px;margin:auto;padding:32px;background:white}h1{font-size:30px}h2{font-size:22px;margin-top:30px}
.table-wrap{overflow:auto}table{width:100%;border-collapse:collapse;font-variant-numeric:tabular-nums;font-size:14px}
th,td{padding:10px 12px;border-bottom:1px solid #dce2e8;text-align:right;white-space:nowrap}
th{background:#28465e;color:white;white-space:normal}th:first-child,td:first-child{text-align:left}
tr:nth-child(even){background:#f5f7fa}a{color:#225d83}.links{font-size:14px}.note{color:#485a68}
@media print{body{background:white}main{padding:0}table{font-size:10px}th,td{padding:6px}.links{display:none}h2{break-after:avoid}tr{break-inside:avoid}}
@media(max-width:700px){main{padding:16px}}
"""


def report(folder, title, intro, tables, notes, workbook_name):
    body = [f"<h1>{html.escape(title)}</h1><p>{html.escape(intro)}</p>",
            f"<p class='links'><a href='{workbook_name}'>Download Excel workbook</a></p>"]
    md = ["# " + title, intro]
    for heading, filename, headers, rows in tables:
        body += [f"<h2>{html.escape(heading)}</h2>", render_table(headers, rows),
                 f"<p class='links'><a href='{filename}'>Download CSV</a></p>"]
        md += ["## " + heading, markdown_table(headers, rows)]
    body += ["<h2>Calculation notes</h2>"] + [f"<p class='note'>{html.escape(n)}</p>" for n in notes]
    md += ["## Calculation notes", *notes]
    (folder / "report.md").write_text("\n\n".join(md) + "\n")
    (folder / "report.html").write_text("<!doctype html><html lang='en'><head><meta charset='utf-8'>"
        "<meta name='viewport' content='width=device-width,initial-scale=1'>"
        f"<title>{html.escape(title)}</title><style>{CSS}</style></head><body><main>" +
        "\n".join(body) + "</main></body></html>")


def numeric_rows(rows):
    return [[r[0], *[float(x) for x in r[1:]]] for r in rows]


cap_tables, delta_tables, cap_sheets, delta_sheets = [], [], [], []
for title, name in SECTIONS:
    headers, rows = read_table(CAP / f"{name}.csv")
    cap_tables.append((title, f"{name}.csv", headers, [[r[0], *[f"{100*float(v):.2f}%" for v in r[1:]]] for r in rows]))
    cap_sheets.append(dict(name=title.replace("-level", "").replace("Taxon-specific global BII", "Taxon BII"),
                           title="2015 " + title,
                           headers=headers, rows=numeric_rows(rows), formats=["@"] + ["0.00%"] * (len(headers)-1),
                           notes=["2015. Full 247,616-tile domain. Land-area-weighted BII.",
                                  "Composition ratios capped before projection. Abundance and BII remain uncapped."]))
    dh, dr = read_table(DELTA / f"{name}_delta_pp.csv")
    delta_tables.append((title + " change (percentage points)", f"{name}_delta_pp.csv", dh,
                         [[r[0], *[f"{float(v):.2f}" for v in r[1:]]] for r in dr]))
    # Retain the reference and capped results next to the Excel subtraction.
    oh, original_rows = read_table(OUTPUT / "08_2015_bii_tables" / f"{name}.csv")
    assert oh == headers == dh
    assert [r[0] for r in rows] == [r[0] for r in original_rows] == [r[0] for r in dr]
    n = len(headers)-1
    delta_sheets.append(dict(name=cap_sheets[-1]["name"], title=title + " change: capped minus original",
                             headers=[headers[0]] + [f"{h} (pp)" for h in headers[1:]],
                             rows=numeric_rows(dr), formats=["@"] + ["0.00"]*n,
                             original_rows=numeric_rows(original_rows),capped_rows=numeric_rows(rows),
                             input_headers=headers, notes=["2015. Delta = capped minus original, in percentage points.",
                             "Negative values indicate a lower BII after capping composition coefficients."]))

ch, cr = read_table(DELTA / "global_bii_comparison.csv")
global_rows = [[r[0], f"{100*float(r[1]):.2f}%", f"{100*float(r[2]):.2f}%",
                f"{float(r[4]):.2f}", f"{100*float(r[5]):.2f}%"] for r in cr]
comparison_headers = ["Coefficient source", "Original BII", "Capped BII", "Delta (pp)", "Relative change"]
write_table(DELTA / "global_bii_comparison_percent.csv",
            ["Coefficient source", "Original BII (%)", "Capped BII (%)", "Delta (pp)", "Relative change (%)"],
            [[r[0],100*float(r[1]),100*float(r[2]),float(r[4]),100*float(r[5])] for r in cr])
delta_tables.insert(0, ("Global comparison", "global_bii_comparison.csv", comparison_headers, global_rows))
# Main Excel delta view has adjacent original/capped values and live arithmetic.
delta_sheets[0] = dict(name="Global BII", title="2015 global BII: capped minus original",
    headers=comparison_headers, rows=[[r[0],float(r[1]),float(r[2]),float(r[4]),float(r[5])] for r in cr],
    formats=["@","0.00%","0.00%","0.00","0.00%"], global_delta=True,
    notes=["Delta = capped minus original, in percentage points.",
           "Relative change = (capped minus original) / original."])

cap_notes = [
    "For each land-use, taxon and selected geography: composition response = min(original response, 1). "
    "The cap is applied to coefficients before land-fraction averaging, rather than to the final tile composition or BII.",
    "BII per taxon and tile = (sum of fraction × abundance coefficient) × (sum of fraction × capped composition coefficient). "
    "Regional means use terrestrial area weights. AEZ methods average the six taxa equally. Abundance and final BII are not capped.",
    "Global aggregate, continent and AEZ rows use the pooled global model. The Global row in the taxon table uses the separate "
    "global taxon-interaction model, so its taxon average does not equal the pooled headline.",
    "The 2015 domain, coefficient fallback selections and full numerical convention are identical to the original tables. "
    "Coefficients flagged as nonestimable remain included. Continental labels are missing or offshore for 111 tiles, which remain in global and AEZ means.",
    "NA = North America; SA = South America. This is a coefficient-cap sensitivity test with no model refitting.",
]
report(CAP, "2015 BII with composition coefficients capped at 1",
       "Same full-tile 2015 workflow, with each compositional-similarity response coefficient capped at 1. BII values are shown as percentages of the primary-minimal reference.",
       cap_tables, cap_notes, "composition_capped_bii.xlsx")
report(DELTA, "2015 BII change after capping composition coefficients",
       "Every delta is composition-capped minus original BII. Negative values mean capped BII is lower. Changes are shown in percentage points, calculated before rounding.",
       delta_tables, ["The global comparison shows both results and their signed difference. Relative change uses the original BII as the denominator.",
       "Numerical differences below 1e-12 on the 0–1 scale are set to zero.",
       "Files ending in _delta.csv store differences on the 0–1 scale. Files ending in _delta_pp.csv store the same differences × 100.",
       *cap_notes], "bii_delta.xlsx")
(DELTA / "README.md").write_text("Delta = capped BII minus original BII. A negative delta means the capped BII is lower.\n\n"
    "Plain CSV files have one header row and no styling. _delta.csv values use the 0–1 BII scale. "
    "_delta_pp.csv values are percentage-point differences (100 × delta). "
    "global_bii_comparison_percent.csv gives original/capped BII in percent, delta in percentage points and relative change in percent.\n")

with (FIT / "fit_metrics_by_aez.csv").open() as f:
    metrics = list(csv.DictReader(f))
keys = [(r["scope"], r["component"], r["aez"]) for r in metrics]
assert len(metrics) == len(set(keys)) == 108
lookup = dict(zip(keys, metrics))
headers = ["AEZ", "Abundance observations", "Abundance studies", "Abundance R2 fixed only",
           "Abundance R2 fixed + random", "Composition pairs", "Composition studies",
           "Composition R2 fixed only", "Composition R2 fixed + random"]
r2_tables, r2_sheets = [], []
for scope, title in [("aez", "Detailed AEZ model"), ("aez_group", "Climate-group model"), ("global", "Global taxon model")]:
    rows = []
    for i in range(1, 19):
        row = [f"AEZ{i}"]
        for component in ["abundance", "composition"]:
            m = lookup[scope, component, f"AEZ{i}"]
            row += [int(m["n_observations"]), int(m["n_studies"])]
            for metric in ["fixed_r2_sse", "conditional_r2_sse"]:
                value = float(m[metric]) if m[metric] else None
                assert value is None or (math.isfinite(value) and value <= 1+1e-10)
                assert int(m["n_observations"]) > 0 or value is None
                row.append(value)
        rows.append(row)
    name = "aez_r2" if scope == "aez" else f"aez_r2_{scope}"
    write_table(R2 / f"{name}.csv", headers, rows)
    display = [[r[0], *["Unavailable" if v is None else f"{v:.3f}" if j in (3,4,7,8) else f"{v:,}"
                        for j, v in enumerate(r[1:], 1)]] for r in rows]
    write_table(R2 / f"{name}_copy.tsv", headers, display, "\t")
    r2_tables.append((title, f"{name}.csv", headers, display))
    r2_sheets.append(dict(name={"aez":"AEZ R2","aez_group":"Climate-group R2","global":"Global R2"}[scope],
        title=title + ": within-AEZ R²", headers=headers,
        rows=[["Unavailable" if v is None else v for v in r] for r in rows],
        formats=["@","#,##0","#,##0","0.000","0.000","#,##0","#,##0","0.000","0.000"],
        notes=["R² = 1 − SSE / within-AEZ SST. Exact full-data metrics from the existing plots.",
               "Fixed only: fixed effects. Fixed + random: fitted study/block/site intercepts.",
               "Abundance: square-root scale. Composition: adjusted-logit similarity scale.",
               "Unavailable = no fitted data or undefined SST. Negative values are retained.",
               "In-sample fit. The 5/8-study thresholds select coefficients after fitting."]))
r2_notes = [
    "The first table reports the detailed AEZ model used in the individual-AEZ plots. Additional tables show the global taxon and climate-group specifications on the same AEZ observations.",
    "R² = 1 − sum((observed − fitted)²) / sum((observed − within-AEZ observed mean)²). "
    "Fixed-only predictions omit random effects; fixed + random predictions include fitted study/block/site intercepts. These are the exact full-data SSE R² values saved for the existing plots, rounded to three decimals for display.",
    "Abundance uses square-root study-scaled abundance. Composition uses adjusted-logit balanced Bray-Curtis similarity. "
    "Composition observation counts are site pairs, which can share studies and sites.",
    "Each specification is a joint model across AEZs, inspected within each AEZ. These within-AEZ metrics are not whole-model Nakagawa marginal/conditional R² and are not held-out validation or BII projection accuracy.",
    "Negative R² values mean greater squared error than predicting that AEZ's observed mean. Unavailable means no fitted observations or undefined within-AEZ total sum of squares, rather than R² = 0.",
    "AEZ13, AEZ17 and AEZ18 have no fitted observations for either response. AEZ1 has no composition observations.",
    "The 5-study and 8-study thresholds select coefficients after fitting, so they do not have separate fitted models or R² values. The composition-cap test does not change model fit or these diagnostics.",
]
report(R2, "Quality of fit by AEZ",
       "All 18 AEZs, showing within-AEZ R² for abundance and composition, with full-data observation and study counts. R² values match the existing fit plots.",
       r2_tables, r2_notes, "aez_r2.xlsx")
source = FIT / "fit_metrics_by_aez.csv"
(R2 / "validation.txt").write_text("All checks passed.\n108 unique scope/component/AEZ records in the source.\n"
    "All 18 AEZs retained for every specification. Values copied from saved full-data plot diagnostics.\n"
    "No-data metrics remain unavailable; negative R² retained. Counts copied exactly.\n"
    f"Source: {source}\nSHA256: {hashlib.sha256(source.read_bytes()).hexdigest()}\n")
payload = [dict(output=str(CAP / "composition_capped_bii.xlsx"), sheets=cap_sheets),
           dict(output=str(DELTA / "bii_delta.xlsx"), sheets=delta_sheets),
           dict(output=str(R2 / "aez_r2.xlsx"), sheets=r2_sheets)]
tmp = Path(os.getenv("PREDICTS_CACHE_DIR", ROOT / "tmp/balanced_bray_curtis")) / "composition_cap_test"
tmp.mkdir(parents=True, exist_ok=True)
(tmp / "workbooks.json").write_text(json.dumps(payload, allow_nan=False))
print("Wrote copyable reports, AEZ R² CSV/TSV tables and workbook inputs.")
