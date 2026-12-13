# Vulnerabilidade social e ICSAP no Sudeste (2015-2025)

Iniciação científica PIC/HU Brasil (HC-UFTM). Estudo ecológico espaço-temporal das internações por condições sensíveis à atenção primária (ICSAP) e do Índice de Vulnerabilidade Social (IVS) nos 1.668 municípios de MG, ES, RJ e SP.

## Como reproduzir

Rode os scripts a partir da raiz do projeto (R 4.6 e Python 3.12), na ordem:

| Script | O que faz | Fonte |
|---|---|---|
| `scripts/01_extrair_sih.R` | Baixa o SIH/SUS (RD) de MG, ES, RJ e SP, de jan/2015 à última competência | FTP DATASUS |
| `scripts/02_agregar_sih.R` | AIH tipo 1 de residentes por município × ano de internação × sexo × faixa × grupo ICSAP | — |
| `scripts/03_populacao_taxas.R` | População SVS por sexo e idade, taxas brutas e padronizadas (padrão: Sudeste 2010), esperados | FTP DATASUS (POPSVS) |
| `scripts/04_cnes_covariaveis.R` | Leitos SUS e equipes ESF (dezembro de cada ano) | FTP DATASUS (CNES) |
| `scripts/05_ivs_extrair.py` | IVS 2010 municipal do Sudeste a partir da base completa do Atlas | ivs.ipea.gov.br (Repositório) |
| `scripts/06_censo2022_sidra.py` | Indicadores municipais do Censo 2022 | SIDRA/IBGE |
| `scripts/07_mortalidade_infantil.R` | Mortalidade infantil 2021-2023 | SIM/SINASC |
| `scripts/08_ivs2010_e_proxy2022.R` | IVS 2010 + IVS-proxy 2022 (12 de 16 indicadores) e validação | — |
| `scripts/09_sensibilidade_ivs_censo2022.R` | Sensibilidade: IVS 2010 × proxy 2022 | — |

`R/lista_icsap.R` tem a lista ICSAP (Portaria SAS/MS 221/2008, 19 grupos) e a função de classificação.

## Decisões metodológicas

- **Numerador:** AIH tipo 1, diagnóstico principal, município de residência e ano de internação. Por isso também são baixadas as competências de 2026.
- **População:** estimativas SVS/DATASUS por município, sexo e idade simples.
- **Padronização:** método direto, sexo e faixas quinquenais (até 80+), com a população do Sudeste em 2010 como padrão. Os esperados vêm da padronização indireta.
- **Cobertura de ESF:** equipes × 3.450 / população, com teto de 100%. Tipos 01, 02 e 03 até 2020 e tipo 70 a partir de 2021.
- **IVS:** o IVS 2010 oficial é a exposição principal (decisão de 22/11/2026). O IVS-proxy do Censo 2022 entra só como análise de sensibilidade, até o Ipea publicar o IVS 2022.

Os dados brutos e intermediários não são versionados (veja `.gitignore`). `dados/final/` guarda os painéis agregados.
