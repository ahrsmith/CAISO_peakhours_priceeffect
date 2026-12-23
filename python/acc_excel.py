import argparse
import csv
import math
import os
import sys
import time

# ---- Reading the R-prepared blocks ----
def to_cell_value(text):
    text = text.strip()
    if text == "" or text.upper() in ("NA", "NAN"):
        return None
    try:
        return float(text)
    except ValueError:
        return text

def read_block(path, skip_cols):
    with open(path, newline="", encoding="utf-8") as f:
        rows = list(csv.reader(f))
    return [[to_cell_value(v) for v in row[skip_cols:]] for row in rows[1:]]

# ---- Writing inputs into the template ----
def write_inputs(template, out_path, manifest):
    import openpyxl

    wb = openpyxl.load_workbook(template)
    with open(manifest, newline="", encoding="utf-8") as f:
        entries = list(csv.DictReader(f))
    for m in entries:
        ws = wb[m["sheet"]]
        block = read_block(m["file"], int(m["skip_cols"]))
        r0, c0 = int(m["row"]), int(m["col"])
        for i, row in enumerate(block):
            for j, value in enumerate(row):
                ws.cell(row=r0 + i, column=c0 + j).value = value
        print("wrote %-28s %5d x %-3d at %s!R%dC%d" % (m["name"], len(block), len(block[0]) if block else 0,
                                                        m["sheet"], r0, c0))
    wb.calculation.calcMode = "auto"
    wb.calculation.fullCalcOnLoad = True
    wb.save(out_path)

# ---- Excel (COM) helpers ----
BUSY_HRESULTS = (-2147418111, -2147417846)
BUSY_TIMEOUT = 1800

def com(call):
    import pywintypes

    t0 = time.time()
    while True:
        try:
            return call()
        except pywintypes.com_error as e:
            if e.hresult not in BUSY_HRESULTS or time.time() - t0 > BUSY_TIMEOUT:
                raise
            time.sleep(0.5)

def excel_app():
    import pythoncom
    import win32com.client as win32

    pythoncom.CoInitialize()
    xl = win32.DispatchEx("Excel.Application")
    com(lambda: setattr(xl, "Visible", False))
    com(lambda: setattr(xl, "DisplayAlerts", False))
    com(lambda: setattr(xl, "ScreenUpdating", False))
    return xl

def open_workbook(xl, path):
    wb = com(lambda: xl.Workbooks.Open(os.path.abspath(path)))
    try:
        if com(lambda: wb.AutoSaveOn):
            com(lambda: setattr(wb, "AutoSaveOn", False))
    except Exception:
        pass
    return wb

def calculate(xl):
    com(xl.CalculateFull)
    while com(lambda: xl.CalculationState) != 0:
        time.sleep(0.2)

def close_excel(xl):
    import pythoncom

    try:
        com(xl.Quit)
    finally:
        pythoncom.CoUninitialize()

def recalc(workbook):
    xl = excel_app()
    try:
        wb = open_workbook(xl, workbook)
        calculate(xl)
        com(wb.Save)
        com(lambda: wb.Close(SaveChanges=False))
    finally:
        close_excel(xl)

# ---- Reading the Detailed Output sheet ----
def as_number(value):
    if isinstance(value, bool) or value is None:
        return math.nan
    if isinstance(value, (int, float)):
        return float(value)
    try:
        return float(value)
    except (TypeError, ValueError):
        return math.nan

def extract_by_label_rule(values):
    n_cols = len(values[0])
    keep = []
    for j in range(n_cols):
        column = [row[j] for row in values]
        has_dollar = any(isinstance(v, str) and "$" in v for v in column)
        all_empty = all(v is None or (isinstance(v, str) and v.strip() == "") for v in column)
        if not has_dollar and not all_empty:
            keep.append(j)
    rows = [[row[j] for j in keep] for row in values]
    rows = [r for r in rows if not all(v is None for v in r)]
    return [[as_number(v) for v in r] for r in rows]

def extract_by_position(values, left_col, first_col, stride, width, n_blocks, n_rows):
    out = []
    for i in range(n_rows):
        row = []
        for k in range(n_blocks):
            start = first_col - left_col + k * stride
            row.extend(as_number(values[i][start + w]) for w in range(width))
        out.append(row)
    return out

def same_matrix(a, b, tol=1e-9):
    if len(a) != len(b) or any(len(x) != len(y) for x, y in zip(a, b)):
        return False
    for x, y in zip(a, b):
        for u, v in zip(x, y):
            if math.isnan(u) and math.isnan(v):
                continue
            if math.isnan(u) or math.isnan(v) or abs(u - v) > tol * max(1.0, abs(u)):
                return False
    return True

def write_matrix(path, header, matrix):
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(header)
        for row in matrix:
            w.writerow(["" if math.isnan(v) else repr(v) for v in row])

# ---- Looping the utility / climate zone dropdowns ----
def run_czs(a):
    components = a.components.split(",")
    years = a.years.split(",")
    header = ["%s_%s" % (c, y) for c in components for y in years]
    n_rows = 8760
    os.makedirs(a.out_dir, exist_ok=True)
    with open(a.runs, newline="", encoding="utf-8") as f:
        runs = list(csv.DictReader(f))

    xl = excel_app()
    status = []
    try:
        wb = open_workbook(xl, a.workbook)
        com(lambda: setattr(xl, "Calculation", -4135))
        dd = com(lambda: wb.Worksheets(a.dropdown_sheet))
        det = com(lambda: wb.Worksheets(a.output_sheet))
        ghg = com(lambda: wb.Worksheets(a.ghg_sheet).Range(a.ghg_range).Value2)
        with open(os.path.join(a.out_dir, "ghg_multipliers.csv"), "w", newline="", encoding="utf-8") as f:
            w = csv.writer(f)
            for row in ghg:
                w.writerow(["" if v is None else v for v in row])

        for n, run in enumerate(runs, start=1):
            t0 = time.time()
            com(lambda: setattr(dd.Range(a.utility_cell), "Value", int(run["utility_num"])))
            com(lambda: setattr(dd.Range(a.cz_cell), "Value", int(run["cz_num"])))
            calculate(xl)
            values = com(lambda: det.Range(det.Cells(a.top_row, a.left_col), det.Cells(a.bottom_row, a.right_col)).Value2)
            values = [list(r) for r in values]
            by_position = extract_by_position(values, a.left_col, a.block_first_col, a.block_stride,
                                              a.block_width, len(components), n_rows)
            by_label = extract_by_label_rule(values)
            agree = same_matrix(by_position, by_label)
            write_matrix(os.path.join(a.out_dir, run["run_name"] + ".csv"), header, by_position)
            status.append((run["run_name"], len(by_label), len(by_label[0]) if by_label else 0,
                           "yes" if agree else "no", round(time.time() - t0, 1)))
            print("[%2d/%d] %s  layout check: %s  (%.1fs)" % (n, len(runs), run["run_name"],
                                                              "ok" if agree else "MISMATCH", time.time() - t0))
            sys.stdout.flush()
        com(lambda: wb.Close(SaveChanges=False))
    finally:
        close_excel(xl)

    with open(os.path.join(a.out_dir, "run_status.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["run_name", "label_rule_rows", "label_rule_cols", "layouts_agree", "seconds"])
        w.writerows(status)

# ---- Command line ----
def main():
    p = argparse.ArgumentParser()
    sub = p.add_subparsers(dest="cmd", required=True)

    pw = sub.add_parser("write")
    pw.add_argument("--template", required=True)
    pw.add_argument("--out", required=True)
    pw.add_argument("--manifest", required=True)

    pr = sub.add_parser("recalc")
    pr.add_argument("--workbook", required=True)

    pc = sub.add_parser("run")
    pc.add_argument("--workbook", required=True)
    pc.add_argument("--runs", required=True)
    pc.add_argument("--out-dir", required=True)
    pc.add_argument("--components", required=True)
    pc.add_argument("--years", required=True)
    pc.add_argument("--dropdown-sheet", default="Dropdowns")
    pc.add_argument("--utility-cell", default="Z4")
    pc.add_argument("--cz-cell", default="AB4")
    pc.add_argument("--output-sheet", default="Detailed Output")
    pc.add_argument("--top-row", type=int, default=9)
    pc.add_argument("--bottom-row", type=int, default=8769)
    pc.add_argument("--left-col", type=int, default=35)
    pc.add_argument("--right-col", type=int, default=388)
    pc.add_argument("--block-first-col", type=int, default=35)
    pc.add_argument("--block-stride", type=int, default=33)
    pc.add_argument("--block-width", type=int, default=7)
    pc.add_argument("--ghg-sheet", default="Emissions")
    pc.add_argument("--ghg-range", default="S15:Y16")

    a = p.parse_args()
    if a.cmd == "write":
        write_inputs(a.template, a.out, a.manifest)
    elif a.cmd == "recalc":
        recalc(a.workbook)
    else:
        run_czs(a)

if __name__ == "__main__":
    main()
