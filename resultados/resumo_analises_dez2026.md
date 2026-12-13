# Resumo das análises refeitas (13/12/2026)

Scripts 10 a 13 na pasta `Desktop\Pesquisas\ICSAP-IVS`, rodados sobre a base refeita em novembro (scripts 01 a 09). As figuras estão em `resultados/figuras/`.

## 1. Descrição e tendência (script 10). Bate com outubro

- **ICSAP de 2015 a 2025:** 8,30 milhões. Os grupos mais frequentes são doenças cerebrovasculares (13,0%), infecção urinária (12,8%), insuficiência cardíaca (12,2%) e doenças pulmonares (9,2%). Por sexo, 50,3% são mulheres. Por idade, 48% têm 60 anos ou mais e 14% têm de 0 a 4 anos.
- **Prais-Winsten (Sudeste):**
  - 2015-2025: estacionária (APC −0,3%; IC −3,7 a 3,2).
  - 2015-2019: decrescente (−1,3%/ano).
  - 2021-2025: +6,1%/ano (p = 0,06). Nesse período, MG (+7,2%), ES (+5,7%) e SP (+5,9%) têm crescimento significativo.
- **Joinpoint:** 1 ponto em ~2020,7. A APC é −4,7% antes (IC −8,9 a −0,4) e **+6,3% depois** (IC 0,2 a 12,7).

## 2. Análise espacial (script 11)

- **Moran global (todos com p = 0,001):** ICSAP suavizada 0,36; IVS 0,65; Capital Humano 0,61; Renda e Trabalho 0,77; Infraestrutura 0,40.
- **LISA:** 110 municípios alto-alto de ICSAP (68 em MG, 30 em SP, 6 no ES e 6 no RJ) e 195 baixo-baixo. Só 33 dos 110 também são alto-alto de IVS.
- **Gi\*:** 145 pontos quentes e 205 pontos frios.

## 3. Modelagem multivariável (script 12), corte 2015-2025

**Binomial negativa** (offset do esperado por sexo e idade; ajuste por ESF, leitos, urbanização e porte; todos os VIF < 2):
- IVS: **RR 1,043 (1,014 a 1,073) a cada +0,1**.
- Leitos SUS: RR 1,17 a cada +10 por 10 mil.
- Cobertura de ESF: 1,017; urbanização: 1,018.
- Por dimensão: Capital Humano 1,051 e Renda e Trabalho 1,042 (significativas); Infraestrutura 1,010 (não significativa).

**Interação IVS × leitos** (p = 3 × 10⁻¹⁰): sem leito SUS, o RR do IVS fica em 1,00. Com 10 leitos por 10 mil, sobe para 1,05; com 20, para 1,11; com 30, para 1,18.

**Modelos espaciais:** o Moran dos resíduos é significativo, e os LM robustos indicam o lag (adjRSlag p < 0,001; adjRSerr p = 0,06). O AIC fica em 1.586 no lag, 1.636 no erro e 2.076 no OLS. O ρ é 0,60, e o impacto total de +0,1 no IVS é de **+6,6% (p = 0,04)**.

**GWR** (88 vizinhos): R² 0,57, contra 0,19 do OLS. O efeito local do IVS vai de −33% a +51%. É positivo e significativo em 150 municípios e negativo em 46.

## 4. Objetivo específico 5: IVS × ICSAP por grupo de causa (novo)

São 19 modelos binomiais negativos com o mesmo ajuste. O RR é por +0,1 no IVS, e o p foi corrigido por FDR.

| Associação | Grupos (RR) |
|---|---|
| Positiva, forte | deficiências nutricionais 1,44; asma 1,39; gastroenterites 1,17; insuficiência cardíaca 1,13; diabetes 1,13 |
| Positiva, moderada | inflamação pélvica feminina 1,08; pele e subcutâneo 1,07; epilepsias 1,07; hipertensão 1,07; cerebrovasculares 1,07; imunopreveníveis 1,06 |
| Negativa | angina 0,83; ouvido, nariz e garganta 0,89 |
| Sem associação | infecção urinária, úlcera, doenças pulmonares, pneumonias bacterianas, pré-natal e parto, anemia |

A angina tem associação inversa. Uma explicação plausível é que a internação por angina depende de acesso a cardiologia e hemodinâmica, que se concentra nos municípios menos vulneráveis.

## 5. Modelo bayesiano espaço-temporal (script 13, INLA)

| Modelo | WAIC | IVS (RR por +0,1) |
|---|---|---|
| M0: Poisson, BYM2 + RW1 | 985.739 (mal especificado, pD negativo) | 1,020 (0,980 a 1,061) |
| M1: binomial negativa, BYM2 + RW1 | 186.657 | 1,031 (0,992 a 1,071) |
| **M2: Poisson, BYM2 + RW1 + interação tipo I** | **156.880** | **1,027 (0,988 a 1,068)** |
| M3: M2 + IVS × leitos | 156.881 | interação 1,010 (0,999 a 1,020) |

No M2, os leitos dão RR 1,051, a urbanização 1,015 e a ESF 1,001. O φ = 0,69, então cerca de 70% da variação espacial é estruturada. O efeito temporal cai para 0,81 e 0,80 em 2020-2021 e sobe para 1,15 em 2025.

**Diferença importante em relação a outubro:** naquela versão, o IVS no M2 era significativo (1,046; IC 1,006 a 1,086). Agora, com o WAIC praticamente igual, o intervalo inclui 1. Mesmo sem nenhuma covariável, o IVS fica em 0,99 (0,95 a 1,03). A explicação mais provável é a confusão espacial: o IVS tem forte estrutura espacial (Moran 0,65), e o efeito BYM2 absorve a parte dele que segue a vizinhança. Por isso, o resultado do modelo bayesiano depende da especificação e deve ser apresentado com essa ressalva.

## 6. O que mudou em relação a outubro

Os números descritivos, de tendência e de autocorrelação são iguais. As estimativas dos modelos são menores, e a explicação mais provável é que o conjunto de covariáveis de outubro (que ficou no outro computador) não é idêntico ao de agora:

| Estimativa | Outubro | Agora |
|---|---|---|
| RR da binomial negativa | 1,07 | 1,04 |
| Impacto do lag | +10,3% | +6,6% |
| IVS no INLA | 1,046 | 1,027 (não significativo) |

O sentido é o mesmo, e a interação IVS × leitos continua sendo o achado mais robusto. A partir de agora, os números de referência são estes, porque são reprodutíveis pelos scripts versionados.
