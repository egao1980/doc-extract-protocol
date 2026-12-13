"""Regenerate the Office fixtures for tests/office-test.lisp (issue #6).

    uv run --with openpyxl==3.1.5 --with python-docx==1.1.2 \
        python -I tests/fixtures/make-office-fixtures.py tests/fixtures

openpyxl-report.xlsx  openpyxl: inline strings (t="inlineStr"), no sharedStrings.xml
excel-report.xlsx     Excel layout: shared strings by index, numbers, a formula
                      with its cached value, two sheets
python-docx-report.docx  heading, a paragraph split into runs mid-word,
                      an entity (R&D), a 2x2 table
office-formats.xlsx   (issue #7) number formats: built-in ids and custom codes,
                      dates and times in the 1900 date system (with serials 0,
                      59, 60 and 61 around the leap-year bug), a hidden sheet,
                      core properties
office-1904.xlsx      the same dates in the 1904 date system
office-lists.docx     (issue #7) bullet and numbered lists on two levels,
                      header and footer, core properties
office-types.xlsx     (issue #14) General numbers, booleans and number-like
                      strings: the typed value openpyxl reads (data_type)
office-expected.sexp  openpyxl's own reading of the date cells (datetime / time
                      isoformat, timedelta seconds) and the core properties as
                      python-docx / openpyxl read them: the tests compare
                      against these
"""
import os
import sys
import zipfile

out = sys.argv[1]

from openpyxl import Workbook

wb = Workbook()
ws = wb.active
ws.title = "Sales"
for row in [["region", "q1", "q2"], ["North", 120, 135], ["South", 98, 110]]:
    ws.append(row)
wb.save(os.path.join(out, "openpyxl-report.xlsx"))

# Excel-written shape, kept minimal: openpyxl cannot write sharedStrings or
# cached formula values, so the parts are written by hand.
CT = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/><Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/><Override PartName="/xl/worksheets/sheet2.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/><Override PartName="/xl/sharedStrings.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sharedStrings+xml"/></Types>"""
RELS = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>"""
WB = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets><sheet name="Totals" sheetId="1" r:id="rId1"/><sheet name="Notes" sheetId="2" r:id="rId2"/></sheets></workbook>"""
WB_RELS = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/><Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet2.xml"/><Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/sharedStrings" Target="sharedStrings.xml"/></Relationships>"""
# Shared strings deliberately not in cell order: index 0 is "North".
SST = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<sst xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" count="5" uniqueCount="5"><si><t>North</t></si><si><t>region</t></si><si><t>total</t></si><si><r><rPr><b/><vertAlign val="superscript"/></rPr><t>q</t></r><r><t>2</t></r></si><si><t>R&amp;D only</t></si></sst>"""
SHEET1 = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData><row r="1"><c r="A1" t="s"><v>1</v></c><c r="B1" t="s"><v>3</v></c><c r="C1" t="s"><v>2</v></c></row><row r="2"><c r="A2" t="s"><v>0</v></c><c r="B2"><v>135</v></c><c r="C2"><f>B2*2</f><v>270</v></c></row></sheetData><tableParts count="0"/></worksheet>"""
SHEET2 = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData><row r="1"><c r="A1" t="s"><v>4</v></c></row></sheetData></worksheet>"""
with zipfile.ZipFile(os.path.join(out, "excel-report.xlsx"), "w", zipfile.ZIP_DEFLATED) as z:
    z.writestr("[Content_Types].xml", CT)
    z.writestr("_rels/.rels", RELS)
    z.writestr("xl/workbook.xml", WB)
    z.writestr("xl/_rels/workbook.xml.rels", WB_RELS)
    z.writestr("xl/sharedStrings.xml", SST)
    z.writestr("xl/worksheets/sheet1.xml", SHEET1)
    z.writestr("xl/worksheets/sheet2.xml", SHEET2)

import docx

d = docx.Document()
d.add_heading("Quarterly report", 1)
p = d.add_paragraph()
p.add_run("Sales gr")
p.add_run("ew").bold = True
p.add_run(" in both regions.")
d.add_paragraph("R&D grew too.")
t = d.add_table(rows=2, cols=2)
t.cell(0, 0).text = "region"
t.cell(0, 1).text = "q2"
t.cell(1, 0).text = "North"
t.cell(1, 1).text = "135"
d.save(os.path.join(out, "python-docx-report.docx"))

# Issue #7: number formats, date systems, lists, headers / footers, core
# properties.
import datetime
from openpyxl import load_workbook
from openpyxl.utils.datetime import CALENDAR_MAC_1904

CREATED = datetime.datetime(2024, 1, 2, 3, 4, 5)
MODIFIED = datetime.datetime(2025, 6, 7, 8, 9, 10)

# (value, number_format); column A is a label, column B the value.
FORMAT_ROWS = [
    ("iso date", datetime.datetime(2025, 11, 30), "yyyy-mm-dd"),
    ("date time", datetime.datetime(2025, 11, 30, 14, 5, 9), "yyyy-mm-dd h:mm:ss"),
    ("id 14", datetime.datetime(2025, 11, 30), "mm-dd-yy"),
    ("id 15", datetime.datetime(2025, 11, 30), "d-mmm-yy"),
    ("long date", datetime.datetime(2025, 11, 30), "dddd, mmmm d, yyyy"),
    ("id 18", datetime.time(14, 5, 9), "h:mm AM/PM"),
    ("id 21", 0.5, "h:mm:ss"),
    ("id 22", datetime.datetime(2025, 11, 30, 18, 30), "m/d/yyyy h:mm"),
    ("id 46", datetime.timedelta(hours=26, minutes=3), "[h]:mm:ss"),
    ("ms", datetime.datetime(2025, 11, 30, 1, 2, 3, 250000), "hh:mm:ss.000"),
    ("serial 0", 0, "yyyy-mm-dd"),
    ("serial 1", datetime.datetime(1900, 1, 1), "yyyy-mm-dd"),
    ("serial 59", datetime.datetime(1900, 2, 28), "yyyy-mm-dd"),
    ("serial 60", 60, "yyyy-mm-dd"),
    ("serial 61", 61, "yyyy-mm-dd"),
    ("id 10", 0.25, "0.00%"),
    ("id 4", 1234.5, "#,##0.00"),
    ("negative", -1234.5, "#,##0.00;[Red](#,##0.00)"),
    ("currency", 1234.5, '"$"#,##0.00'),
    ("id 11", 12345.678, "0.00E+00"),
    ("id 12", 1.5, "# ?/?"),
    ("zero", 0, '0.00;-0.00;"zero"'),
    ("literal", 42, "000-00"),
    ("thousands", 1234567, "#,##0,"),
    ("float noise", 0.1 + 0.2, "0.000"),
    ("text", "Text", "@"),
    ("general", 135, "General"),
]

for name, epoch in [("office-formats.xlsx", None), ("office-1904.xlsx", CALENDAR_MAC_1904)]:
    wb = Workbook()
    if epoch is not None:
        wb.epoch = epoch
    ws = wb.active
    ws.title = "Formats"
    for i, (label, value, fmt) in enumerate(FORMAT_ROWS, start=1):
        ws.cell(row=i, column=1, value=label)
        c = ws.cell(row=i, column=2, value=value)
        c.number_format = fmt
    hidden = wb.create_sheet("Hidden")
    hidden["A1"] = "secret"
    hidden.sheet_state = "hidden"
    wb.properties.title = "Formats workbook"
    wb.properties.creator = "Fixture Bot"
    wb.properties.created = CREATED
    wb.properties.modified = MODIFIED
    wb.save(os.path.join(out, name))

# Issue #14: General cells keep their type. Column B holds the value.
TYPE_ROWS = [
    ("int", 120), ("negative", -3), ("float", 1.5), ("float noise", 0.1 + 0.2),
    ("big", 1e20), ("small", 1e-3), ("true", True), ("false", False),
    ("text 120", "120"), ("text TRUE", "TRUE"), ("text", "plain"),
]
wb = Workbook()
ws = wb.active
ws.title = "Types"
for i, (label, value) in enumerate(TYPE_ROWS, start=1):
    ws.cell(row=i, column=1, value=label)
    ws.cell(row=i, column=2, value=value)
wb.properties.created = CREATED
wb.properties.modified = MODIFIED
wb.save(os.path.join(out, "office-types.xlsx"))

d = docx.Document()
cp = d.core_properties
cp.title = "Lists and furniture"
cp.author = "Fixture Bot"
cp.subject = "issue 7"
cp.keywords = "lists; headers"
cp.language = "en-GB"
cp.created = CREATED
cp.modified = MODIFIED
cp.last_modified_by = "Editor Bot"
cp.revision = 3
sec = d.sections[0]
sec.header.paragraphs[0].text = "Running head"
sec.footer.paragraphs[0].text = "Page footer"
d.add_heading("Shopping", 1)
d.add_paragraph("Fruit", style="List Bullet")
d.add_paragraph("Apples", style="List Bullet 2")
d.add_paragraph("Pears", style="List Bullet 2")
d.add_paragraph("Bread", style="List Bullet")
d.add_paragraph("Between the lists.")
d.add_paragraph("First step", style="List Number")
d.add_paragraph("Second step", style="List Number")
d.add_paragraph("Sub step", style="List Number 2")
d.add_paragraph("Third step", style="List Number")
d.save(os.path.join(out, "office-lists.docx"))


def lisp_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def iso_z(dt):
    return dt.strftime("%Y-%m-%dT%H:%M:%SZ")


with open(os.path.join(out, "office-expected.sexp"), "w") as f:
    f.write(";;; Written by make-office-fixtures.py: openpyxl / python-docx readings.\n")
    f.write("(:xlsx-dates\n (")
    for name in ["office-formats.xlsx", "office-1904.xlsx"]:
        ws = load_workbook(os.path.join(out, name))["Formats"]
        for row in ws.iter_rows(min_col=2, max_col=2):
            c = row[0]
            if not c.is_date:
                continue
            v = c.value
            if isinstance(v, datetime.timedelta):
                kind, val = ":duration", repr(v.total_seconds()) + "d0"
            elif isinstance(v, datetime.datetime):
                kind, val = ":datetime", lisp_string(v.isoformat())
            else:
                kind, val = ":time", lisp_string(v.isoformat())
            f.write("\n  (%s %s %s %s %s)" % (lisp_string(name), lisp_string(c.coordinate),
                                            lisp_string(c.number_format), kind, val))
    f.write(")\n")
    f.write(" :xlsx-types\n (")
    for row in load_workbook(os.path.join(out, "office-types.xlsx"))["Types"].iter_rows(min_col=2, max_col=2):
        c = row[0]
        v = c.value
        if c.data_type == "b":
            kind, val = ":boolean", "t" if v else "nil"
        elif c.data_type == "n" and isinstance(v, int):
            kind, val = ":number", str(v)
        elif c.data_type == "n":
            r = repr(v)
            kind, val = ":number", r.replace("e", "d") if "e" in r else r + "d0"
        else:
            kind, val = "nil", "nil"
        f.write("\n  (%s %s %s)" % (lisp_string(c.coordinate), kind, val))
    f.write(")\n")
    p = load_workbook(os.path.join(out, "office-formats.xlsx")).properties
    f.write(" :xlsx-core (:title %s :creator %s :created %s :modified %s)\n"
            % (lisp_string(p.title), lisp_string(p.creator), lisp_string(iso_z(p.created)),
               lisp_string(iso_z(p.modified))))
    cp = docx.Document(os.path.join(out, "office-lists.docx")).core_properties
    f.write(" :docx-core (:title %s :creator %s :subject %s :keywords %s :language %s"
            " :last-modified-by %s :revision %d :created %s :modified %s))\n"
            % (lisp_string(cp.title), lisp_string(cp.author), lisp_string(cp.subject),
               lisp_string(cp.keywords), lisp_string(cp.language),
               lisp_string(cp.last_modified_by), cp.revision,
               lisp_string(iso_z(cp.created)), lisp_string(iso_z(cp.modified))))
print("ok")
