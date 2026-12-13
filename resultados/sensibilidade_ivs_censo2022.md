# Sensibilidade: IVS 2010 × indicadores do Censo 2022

Data: 22/11/2026. Scripts em `scripts/01` a `scripts/09` (pasta `Desktop\Pesquisas\ICSAP-IVS`).

## 1. Base refeita neste computador

| Conferência | Outubro (outro computador) | Agora |
|---|---|---|
| AIH tipo 1 de residentes, 2015-2025 | 52,8 milhões | 52.780.236 |
| Taxa padronizada MG 2015 / 2019 / 2021 / 2025 | 109 / 104 / 76 / 105 | 109 / 104 / 76 / 105 |
| Taxa padronizada RJ 2015 / 2019 / 2021 / 2025 | 61 / 58 / 51 / 65 | 61 / 58 / 50 / 65 |
| Equipes ESF em MG, 2019 / 2021 | 5.656 / 5.971 | 5.658 / 5.971 |
| Moran global do IVS | 0,65 | 0,653 |

## 2. O IVS-proxy 2022

O Ipea ainda não publicou o IVS municipal do Censo 2022. Com o que o IBGE já divulgou por município (SIDRA) e com o SIM/SINASC 2021-2023, dá para refazer 12 dos 16 indicadores do IVS:

| Dimensão | Indicadores (2022) | Tabela SIDRA / fonte |
|---|---|---|
| Infraestrutura | % em domicílio com esgotamento inadequado; % sem coleta de lixo; % de pobres (≤ ½ SM) com deslocamento ao trabalho > 1 h | 9397, 9541, 10331 |
| Capital Humano | mortalidade infantil (Bayes empírico); % 0-5 anos fora da escola; % 6-14 fora da escola; % mulheres 12-17 com filhos; analfabetismo 15+ | SIM/SINASC, 10056, 10075, 9543 |
| Renda e Trabalho | % pobres (≤ ½ SM per capita); desocupação 14+; informalidade (não contribuintes); trabalho de 10-13 anos | 10296, 9517, 10264, 10253 |

Ficam de fora (sem divulgação municipal): mães chefes sem fundamental, crianças em domicílio sem ninguém com fundamental, jovens nem-nem pobres, dependência de idosos.

Método (igual nos dois anos): min-máx entre os 1.668 municípios, média simples na dimensão e média das 3 dimensões.

**Validação:** o mesmo conjunto reduzido calculado com os dados de 2010 reproduz o IVS 2010 oficial com r = 0,94 (Renda e Trabalho 0,98; Capital Humano 0,93; Infraestrutura 0,83).

**2010 × 2022:** IVS 2010 oficial × proxy 2022, r = 0,80 (Spearman 0,75). A Renda e Trabalho mudou pouco (r = 0,83), o analfabetismo quase nada (0,97). A Infraestrutura mudou bastante (0,62), mas em parte por definição: o indicador de lixo de 2010 é só da área urbana, e o de 2022 inclui a rural (a mediana de MG foi de 1,7% para 11,8%).

## 3. Modelos (binomial negativa, offset do esperado por sexo e idade)

Ajuste: cobertura de ESF, leitos SUS/10 mil, urbanização 2010 e porte. RR por +0,1 no índice (IC 95%).

| Período | IVS 2010 oficial | Proxy 2010 (12 ind.) | Proxy 2022 | Proxy 2022 sem Infraestrutura |
|---|---|---|---|---|
| 2015-2025 | 1,043 (1,014-1,073) | 1,072 (1,038-1,108) | 1,068 (1,031-1,105) | 1,078 (1,041-1,118) |
| 2015-2019 | 1,045 (1,011-1,080) | 1,078 (1,038-1,119) | 1,072 (1,029-1,116) | 1,089 (1,044-1,135) |
| 2022-2025 | 1,035 (1,008-1,063) | 1,061 (1,029-1,093) | 1,058 (1,025-1,093) | 1,064 (1,029-1,100) |

AIC 2015-2025: IVS oficial 26.904; proxy 2010 26.895; proxy 2022 26.899. Em 2022-2025: 23.566; 23.558; 23.561.

- O sinal e a significância não mudam com nenhuma das versões.
- Os proxies têm efeito e ajuste um pouco melhores que o IVS oficial, mas o proxy de 2010 também tem. Então o ganho vem de usar o conjunto reduzido de indicadores, e não de os dados serem de 2022. Mesmo em 2022-2025, o proxy 2022 não ajusta melhor que o proxy 2010.
- A interação IVS × leitos se mantém em todas as versões (p < 0,001). Sem leito SUS no município, o RR do índice fica perto de 1 (0,99 a 1,02).
- Por dimensão (2015-2025), Capital Humano e Renda e Trabalho são significativas nos dois anos. A Infraestrutura só fica significativa na versão 2022 (RR 1,027), o que é coerente com a mudança de definição.

**Modelo espacial lag (log O/E, 2015-2025):** ρ ≈ 0,60 nas três versões. O impacto total de +0,1 no índice é de +6,6% com o IVS 2010 (p = 0,04), +8,4% com o proxy 2022 (p = 0,04) e +10,0% com o proxy 2022 sem Infraestrutura (p = 0,02). O AIC é praticamente igual.

## 4. Conclusão

Usar o Censo 2022 não muda as conclusões. Por isso, a recomendação é manter o **IVS 2010 oficial como exposição principal**, porque é o índice validado, citado no projeto e comparável com a literatura. O **proxy 2022 entra como análise de sensibilidade**, mostrando que a associação não se deve à defasagem de 2010. Quando o Ipea publicar o IVS do Censo 2022, ele pode substituir o proxy.

Observação: o RR do IVS oficial (1,043) está menor que o de outubro (1,07) porque a especificação das covariáveis não é idêntica, já que o script de outubro ficou no outro computador. A direção e a significância são as mesmas.
