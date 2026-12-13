# Extrai do atlasivs_dadosbrutos_pt_v2.xlsx (Ipea) as linhas municipais de 2010 (total) de MG, ES, RJ e SP.
# Uso: python -I scripts/05_ivs_extrair.py <xlsx> <csv_saida>
import sys, csv, openpyxl

xlsx, out = sys.argv[1], sys.argv[2]
wb = openpyxl.load_workbook(xlsx, read_only=True)
print("abas:", wb.sheetnames, flush=True)
n = 0
with open(out, "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f)
    for ws in wb.worksheets:
        rows = ws.iter_rows(values_only=True)
        header = [str(h) for h in next(rows)]
        if "nivel" not in header:
            continue
        ix = {h: i for i, h in enumerate(header)}
        if n == 0:
            w.writerow(header)
        for r in rows:
            if "municipio" not in str(r[ix["nivel"]]):
                continue
            if str(r[ix["ano"]]) != "2010":
                continue
            if str(r[ix["uf"]]) not in ("31", "32", "33", "35"):
                continue
            if not all(str(r[ix[k]]).startswith("Total") for k in ("label_cor","label_sexo","label_sit_dom")):
                continue
            w.writerow(r)
            n += 1
print("linhas:", n)
