"""Create the editable Methods table using the bundled document runtime."""
from pathlib import Path
import csv
from docx import Document
from docx.shared import Inches, Pt, RGBColor
from docx.enum.table import WD_TABLE_ALIGNMENT, WD_CELL_VERTICAL_ALIGNMENT
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "predicts_modeling/output/11_sampling_coverage"


def main():
    with (OUT / "aez_sample_site_counts.csv").open() as handle:
        rows = list(csv.DictReader(handle))
    n_sites = sum(int(x["sites"]) for x in rows)
    n_samples = sum(int(x["samples"]) for x in rows)
    assert n_sites == 29913 and n_samples == 3500868
    doc = Document()
    section = doc.sections[0]
    section.page_width = Inches(8.5)
    section.page_height = Inches(11)
    section.top_margin = section.bottom_margin = Inches(.8)
    section.left_margin = section.right_margin = Inches(.85)
    normal = doc.styles["Normal"]
    normal.font.name = "Times New Roman"
    normal.font.size = Pt(11)
    normal.paragraph_format.space_after = Pt(7)
    normal.paragraph_format.line_spacing = 1.08
    title = doc.styles["Title"]
    title.font.name = "Times New Roman"
    title.font.size = Pt(16)
    title.font.bold = True
    title.font.color.rgb = RGBColor(0, 0, 0)
    title.paragraph_format.space_after = Pt(12)
    # The bundled default Word template can carry a blue rule in Title.
    # Remove inherited paragraph borders and theme fonts for a plain manuscript table.
    for style in doc.styles:
        for border in list(style.element.iter(qn("w:pBdr"))):
            border.getparent().remove(border)
    title_paragraph = doc.add_paragraph("PREDICTS samples and sites by AEZ", style="Title")
    for run in title_paragraph.runs:
        run.font.name = "Times New Roman"
        run.font.size = Pt(16)
        run.font.bold = True
        rfonts = run._element.get_or_add_rPr().rFonts
        for attr in ["asciiTheme", "hAnsiTheme", "eastAsiaTheme", "cstheme"]:
            rfonts.attrib.pop(qn(f"w:{attr}"), None)
    p = doc.add_paragraph()
    r = p.add_run("Table X. ")
    r.bold = True
    p.add_run("Numbers of sites and abundance records retained after preprocessing and AEZ assignment.")
    p.paragraph_format.keep_with_next = True
    p.paragraph_format.space_after = Pt(10)
    table = doc.add_table(rows=1, cols=3)
    table.alignment = WD_TABLE_ALIGNMENT.CENTER
    table.autofit = False
    widths = [1.3, 2.0, 2.5]
    for col, width in zip(table.columns, widths):
        col.width = Inches(width)
    for i, text in enumerate(["AEZ", "Sites", "Abundance records"]):
        table.rows[0].cells[i].text = text
    header = OxmlElement("w:tblHeader")
    table.rows[0]._tr.get_or_add_trPr().append(header)
    all_rows = rows + [{"aez": "Total", "sites": n_sites, "samples": n_samples}]
    for item in all_rows:
        cells = table.add_row().cells
        cells[0].text = item["aez"]
        cells[1].text = f'{int(item["sites"]):,}'
        cells[2].text = f'{int(item["samples"]):,}'
    for ri, row in enumerate(table.rows):
        for ci, (cell, width) in enumerate(zip(row.cells, widths)):
            cell.width = Inches(width)
            cell.vertical_alignment = WD_CELL_VERTICAL_ALIGNMENT.CENTER
            tcpr = cell._tc.get_or_add_tcPr()
            margins = OxmlElement("w:tcMar")
            for edge, value in (("top", 45), ("bottom", 45), ("left", 100), ("right", 100)):
                element = OxmlElement(f"w:{edge}")
                element.set(qn("w:w"), str(value))
                element.set(qn("w:type"), "dxa")
                margins.append(element)
            tcpr.append(margins)
            borders = OxmlElement("w:tcBorders")
            for edge in ("top", "bottom", "left", "right"):
                element = OxmlElement(f"w:{edge}")
                element.set(qn("w:val"), "single")
                element.set(qn("w:sz"), "4")
                element.set(qn("w:color"), "D9D9D9")
                borders.append(element)
            tcpr.append(borders)
            if ri == 0 or ri == len(table.rows) - 1:
                shade = OxmlElement("w:shd")
                shade.set(qn("w:fill"), "EEEEEE" if ri == 0 else "F6F6F6")
                tcpr.append(shade)
            for p in cell.paragraphs:
                p.alignment = WD_ALIGN_PARAGRAPH.LEFT if ci == 0 else WD_ALIGN_PARAGRAPH.RIGHT
                p.paragraph_format.space_after = Pt(0)
                p.paragraph_format.line_spacing = 1.05
                for run in p.runs:
                    run.font.size = Pt(11)
                    run.bold = ri == 0 or ri == len(table.rows) - 1
    p = doc.add_paragraph()
    p.paragraph_format.space_before = Pt(10)
    p.add_run("Note. ").italic = True
    p.add_run("Samples are retained abundance records. Sites are distinct Study-Block-Site composite identifiers (SSBS); sites sharing coordinates remain distinct. Counts include only the six retained taxonomic groups and six land-use categories with complete identifiers, finite coordinates and measurements, and an AEZ assignment. All 18 AEZs are listed, including those with zero retained sites.")
    p = doc.add_paragraph("Spatial assignment excluded 200 of 30,113 candidate sites and their 75,272 records. The retained dataset comprises 29,913 sites, 3,500,868 records and 706 studies.")
    p.paragraph_format.space_after = Pt(0)
    doc.core_properties.title = "PREDICTS samples and sites by AEZ"
    doc.core_properties.subject = "Retained PREDICTS abundance samples and sites by AEZ"
    doc.core_properties.author = ""
    doc.save(OUT / "aez_sample_site_table.docx")

    caption = (
        "Figure X. Geographic distribution of the filtered PREDICTS abundance dataset. "
        "Continental land is coloured by the 18 agro-ecological zones (AEZs; Ramankutty et al., 2007). "
        "Circles locate retained sites, with radius proportional to log10 of the number of retained abundance records at each site and equal partial transparency. "
        "Crosses identify the 977 sites with one retained record, for which log10(1) = 0. "
        "The dataset contains 3,500,868 abundance records from 29,913 sites in 706 studies after the stated abundance, identifier, numeric-field, land-use, taxonomic and spatial filters. "
        "Sites are defined by their SSBS composite identifiers; distinct sites at identical coordinates overlap. "
        "The map uses WGS84 geographic coordinates and follows the sampling-location presentation of Hudson et al. (2017, Figure 1), with AEZs replacing biomes."
    )
    (OUT / "figure_caption.txt").write_text(caption + "\n")
    lines = ["# PREDICTS samples and sites by AEZ", "", "| AEZ | Sites | Abundance records |", "|:---|---:|---:|"]
    for item in all_rows:
        lines.append(f'| {item["aez"]} | {int(item["sites"]):,} | {int(item["samples"]):,} |')
    lines.extend(["", "Samples are retained abundance records; sites are distinct SSBS identifiers.", "", caption, ""])
    (OUT / "aez_sample_site_table.md").write_text("\n".join(lines))
    print(OUT / "aez_sample_site_table.docx")


if __name__ == "__main__":
    main()
