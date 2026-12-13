# Baixa do SIDRA (IBGE) os indicadores municipais do Censo 2022 usados no IVS-proxy 2022
# (municípios de MG, ES, RJ e SP). Saída: dados/brutos/censo2022/<nome>.csv (formato longo do SIDRA)
# Uso: python -I scripts/06_censo2022_sidra.py <pasta_saida>
import sys, os, json, time, csv, urllib.request

out = sys.argv[1]
os.makedirs(out, exist_ok=True)
LOC = "n6/in%20n3%2031,32,33,35"

# nome: (tabela, variável, classificações "cXXX/cat,cat|all")
consultas = {
    # Infraestrutura urbana
    "esgoto":      ("9397", "382",   "c11558/all/c458/72117/c58/95253/c86/95251"),
    "lixo":        ("9541", "382",   "c67/all/c58/95253/c86/95251"),
    "deslocamento":("10331","13556", "c537/31609,19432,79191,79192/c2/6794/c86/95251/c386/9680,9681,9682,9692"),
    # Capital humano
    "alfabetizacao":("9543","2513",  "c2/6794/c86/95251/c287/100362"),
    "freq_escolar":("10056","3795",  "c58/99749,47813,31615/c2/6794/c86/95251"),
    "maes_jovens": ("10075","13314", "c12291/58895/c1568/120704/c12232/58897,104542"),
    # Renda e trabalho
    "renda_classes":("10296","13604","c2/6794/c86/95251/c386/all"),
    "forca_trabalho":("9517","1641", "c629/all/c2/6794/c86/95251/c1568/120704"),
    "informalidade":("10264","4090", "c2/6794/c86/95251/c526/all/c12064/100971"),
    "ocupacao_10a13":("10253","140", "c12085/all/c2/6794/c86/95251/c58/118282"),
}

def baixa(url):
    for k in range(5):
        try:
            with urllib.request.urlopen(url, timeout=300) as r:
                return json.loads(r.read().decode("utf-8"))
        except Exception as e:
            print("  erro", e, "tentativa", k + 1, flush=True)
            time.sleep(10 * (k + 1))
    raise RuntimeError("falhou: " + url)

for nome, (t, v, cls) in consultas.items():
    arq = os.path.join(out, nome + ".csv")
    if os.path.exists(arq):
        continue
    url = f"https://apisidra.ibge.gov.br/values/t/{t}/{LOC}/v/{v}/p/2022" + (f"/{cls}" if cls else "")
    print(nome, url, flush=True)
    d = baixa(url)
    head = d[0]
    cols = list(head.keys())
    with open(arq, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow([head[c] for c in cols])
        for row in d[1:]:
            w.writerow([row[c] for c in cols])
    print("  linhas:", len(d) - 1, flush=True)
print("FIM")
