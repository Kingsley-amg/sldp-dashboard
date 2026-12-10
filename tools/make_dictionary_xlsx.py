"""
Variable dictionary for the cleaned SLDP dataset, as a formatted Excel workbook.

    python3 tools/make_dictionary_xlsx.py <data_dictionary.csv> <out.xlsx>

Input is written by R/export_clean.R (variable names, labels, types, allowed answers: no data values),
so the workbook is safe to publish on the dashboard and to put inside the data zips.
"""
import csv, sys, datetime as dt
from openpyxl import Workbook
from openpyxl.styles import Alignment, Font, PatternFill, Border, Side
from openpyxl.utils import get_column_letter

src, out = sys.argv[1], sys.argv[2]
rows = list(csv.DictReader(open(src, encoding="utf-8")))
FILES = {"01_patients.csv": "One row per registered patient (Form 1)",
         "02_cem_participants.csv": "One row per CEM participant, Day 0 to Day 28 side by side",
         "03_visits.csv": "One row per CEM contact or visit (Form 2)",
         "04_adverse_events.csv": "One row per adverse event (CEM and Form 3 together)",
         "05_form3_reports.csv": "One row per Form 3 report",
         "06_data_issues.csv": "One row per record flagged by the data-quality checks"}
NAVY, TEAL, SAND = "0F2A44", "0E7C7B", "F7F2E8"
head_font, head_fill = Font(bold=True, color="FFFFFF"), PatternFill("solid", fgColor=NAVY)
thin = Side(style="thin", color="DDE3E8")
wrap = Alignment(wrap_text=True, vertical="top")
COLS = [("variable", "Variable name", 30), ("label", "Label (what it means)", 62), ("type", "Type", 22),
        ("allowed_values", "Allowed answers", 55), ("how_obtained", "Where it comes from", 24), ("in_deidentified", "In de-identified file", 20)]

wb = Workbook()
ws = wb.active; ws.title = "Read me"
info = [("NMEP SLDP pilot: variable dictionary for the cleaned dataset", True),
        (f"Generated {dt.datetime.utcnow():%Y-%m-%d %H:%M} GMT from the live Kobo forms.", False), ("", False),
        ("How to use it", True),
        ("Each sheet lists the variables in one CSV file of the cleaned dataset zip; 'All variables' lists every file together.", False),
        ("Variable name is the column heading in the CSV. Label explains what the column holds, using the question wording from the form where there is one.", False),
        ("All files link by patient_id. Choice answers are stored as their labels; multiple answers are joined with '; '. Dates are YYYY-MM-DD.", False),
        ("'In de-identified file = No' marks names and phone numbers, which appear only in the identified version.", False),
        ("Columns that are empty for every record are left out of a download, so a file may hold fewer columns than listed here.", False), ("", False),
        ("Files", True)] + [(f"{k}: {v}", False) for k, v in FILES.items()]
for i, (t, b) in enumerate(info, 1):
    c = ws.cell(row=i, column=1, value=t); c.font = Font(bold=b, size=14 if i == 1 else 11, color=NAVY if b else "1D2733"); c.alignment = Alignment(wrap_text=True)
ws.column_dimensions["A"].width = 120

def sheet(title, data, with_file):
    s = wb.create_sheet(title[:31])
    cols = ([("file", "File", 24)] if with_file else []) + COLS
    for j, (_, h, w) in enumerate(cols, 1):
        c = s.cell(row=1, column=j, value=h); c.font = head_font; c.fill = head_fill; c.alignment = Alignment(vertical="center", wrap_text=True)
        s.column_dimensions[get_column_letter(j)].width = w
    for i, r in enumerate(data, 2):
        for j, (k, _, _) in enumerate(cols, 1):
            c = s.cell(row=i, column=j, value=r.get(k, "")); c.alignment = wrap; c.border = Border(bottom=thin)
            if k == "variable": c.font = Font(name="Consolas", bold=True, color=TEAL)
            if i % 2 == 0: c.fill = PatternFill("solid", fgColor=SAND)
    s.freeze_panes = "A2" if not with_file else "B2"
    s.auto_filter.ref = f"A1:{get_column_letter(len(cols))}{max(2, len(data) + 1)}"
    s.row_dimensions[1].height = 22

sheet("All variables", rows, True)
for f in FILES:
    sub = [r for r in rows if r["file"] == f]
    if sub: sheet(f.replace(".csv", ""), sub, False)
wb.save(out)
print(f"wrote {out}: {len(rows)} variables")
