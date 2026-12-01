"""Render the requested four 2015 BII tables using the Python standard library."""
from pathlib import Path
import csv
import html
import os

root = Path(__file__).resolve().parents[1]
out = Path(os.getenv("PREDICTS_OUTPUT_DIR", root / "output/15_balanced_bray_curtis")) / "08_2015_bii_tables"
md = ["# 2015 BII averages for the uncapped sensitivity test", "Land-area-weighted averages across 247,616 AEZ-covered LUH2 tiles in 2015. Values are percentages of the primary-minimal reference. See the composition-capped tables for the projection results. AEZ methods give equal weight to the six taxa."]
body = ["<h1>2015 BII averages</h1>", "<p>" + html.escape(md[1]) + "</p>"]
sections = [("Global BII", "global_bii"), ("Taxon-specific global BII", "taxon_specific_global_bii"),
            ("Continent-level BII", "continent_bii"), ("AEZ-level BII", "aez_bii")]
for title, name in sections:
    with (out / (name + ".csv")).open() as f:
        reader = csv.reader(f)
        headers = next(reader)
        rows = [[row[0]] + [f"{100 * float(x):.2f}%" for x in row[1:]] for row in reader]
    md += ["## " + title, "\n".join(["| " + " | ".join(headers) + " |", "| " + " | ".join(["---"] * len(headers)) + " |"] +
                                  ["| " + " | ".join(row) + " |" for row in rows])]
    body += [f"<h2>{title}</h2><div class='table-wrap'><table><thead><tr>" +
             "".join(f"<th>{html.escape(x)}</th>" for x in headers) + "</tr></thead><tbody>" +
             "".join("<tr>" + "".join(f"<td>{html.escape(x)}</td>" for x in row) + "</tr>" for row in rows) +
             f"</tbody></table></div><p class='download'><a href='{name}.csv'>Download CSV</a></p>"]
notes = [
    "The global, continent and AEZ tables use the pooled global regression. The taxon table's Global row uses the global regression with taxon effects.",
    "The full-tile sensitivity calculation includes coefficients flagged as nonestimable in the coefficient audit, principally some urban responses.",
    "For each taxon and tile: BII = (sum of land-use fraction × abundance response) × (sum of land-use fraction × composition response). Regional means are weighted by each tile's terrestrial area. NA = North America; SA = South America. All 18 AEZs partition the global domain. Continental labels are unavailable or offshore for 111 tiles, which remain in the global and AEZ averages.",
]
md += ["## Calculation notes"] + notes
body += ["<h2>Calculation notes</h2>"] + [f"<p>{html.escape(x)}</p>" for x in notes]
body += ["<p><a href='tile_counts_and_area.csv'>Tile counts and areas</a> · <a href='coefficient_estimability_audit.csv'>Estimability audit</a> · <a href='validation.txt'>Validation</a></p>"]
css = "body{font:16px/1.55 system-ui,sans-serif;color:#233642;background:#f4f7f8;margin:0}main{max-width:1100px;margin:auto;background:#fff;padding:32px}h1{font-size:32px}h2{margin-top:32px;font-size:23px}.table-wrap{overflow:auto}table{border-collapse:collapse;width:100%;font-variant-numeric:tabular-nums}th,td{border-bottom:1px solid #dae3e7;padding:10px;text-align:right;white-space:nowrap}th:first-child,td:first-child{text-align:left;white-space:normal}th{background:#edf3f4}tr:nth-child(even){background:#f8fafb}a{color:#007582}.download{font-size:13px}@media(max-width:700px){main{padding:16px}h1{font-size:28px}}"
(out / "report.md").write_text("\n\n".join(md) + "\n")
(out / "report.html").write_text("<!doctype html><html lang='en'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width,initial-scale=1'><title>2015 BII averages</title><style>" + css + "</style></head><body><main>" + "\n".join(body) + "</main></body></html>")
print(out / "report.html")
