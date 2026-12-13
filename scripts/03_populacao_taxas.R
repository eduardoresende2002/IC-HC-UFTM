# População SVS/DATASUS por município × sexo × faixa etária (2010, 2015-2025) e
# taxas brutas e padronizadas (método direto, padrão = Sudeste 2010) de ICSAP por 10 mil hab.
suppressPackageStartupMessages({library(arrow); library(dplyr); library(tidyr)})

faixas <- c(seq(0, 80, 5), Inf)
rot_faixa <- c(sprintf("%02d-%02d", seq(0, 75, 5), seq(4, 79, 5)), "80+")

le_pop <- function(f) {
  d <- foreign::read.dbf(f, as.is = TRUE)
  names(d) <- toupper(names(d))
  d |>
    filter(substr(COD_MUN, 1, 2) %in% c("31", "32", "33", "35")) |>
    mutate(mun6 = substr(COD_MUN, 1, 6), ano = as.integer(ANO),
           sexo = ifelse(SEXO == "1", "M", "F"),
           faixa = as.character(cut(as.integer(IDADE), faixas, right = FALSE, labels = rot_faixa))) |>
    group_by(mun6, ano, sexo, faixa) |>
    summarise(pop = sum(POP), .groups = "drop")
}
arqs <- list.files("dados/brutos/pop", pattern = "(?i)^pop[0-9]{2}[.]dbf$", full.names = TRUE)
pop <- bind_rows(lapply(arqs, le_pop))
cat("anos:", sort(unique(pop$ano)), " municípios:", n_distinct(pop$mun6), "\n")
write_parquet(pop, "dados/intermed/pop_mun_sexo_faixa.parquet")

padrao <- pop |> filter(ano == 2010) |> group_by(sexo, faixa) |> summarise(pop_pad = sum(pop), .groups = "drop") |>
  mutate(w = pop_pad / sum(pop_pad))

agg <- read_parquet("dados/intermed/sih_agregado.parquet")
icsap <- agg |> filter(!is.na(grupo), !is.na(sexo), !is.na(faixa)) |>
  group_by(mun6, ano, sexo, faixa) |> summarise(obs = sum(n), .groups = "drop")
tot <- agg |> filter(!is.na(sexo), !is.na(faixa)) |>
  group_by(mun6, ano) |> summarise(internacoes = sum(n), .groups = "drop")

estr <- pop |> filter(ano >= 2015) |>
  left_join(icsap, by = c("mun6", "ano", "sexo", "faixa")) |>
  mutate(obs = coalesce(obs, 0L))

semPop <- anti_join(icsap |> distinct(mun6, ano), pop |> distinct(mun6, ano), by = c("mun6", "ano"))
cat("combinações município-ano com ICSAP sem população:", nrow(semPop), "\n")

# Esperados por padronização indireta (taxas específicas do Sudeste no período todo)
taxa_ref <- estr |> group_by(sexo, faixa) |> summarise(r = sum(obs) / sum(pop), .groups = "drop")

painel <- estr |>
  left_join(padrao, by = c("sexo", "faixa")) |>
  left_join(taxa_ref, by = c("sexo", "faixa")) |>
  group_by(mun6, ano) |>
  # Atenção: esperado e taxa_padr usam a população por estrato, então vêm ANTES de resumir pop
  summarise(icsap = sum(obs), esperado = sum(r * pop),
            taxa_padr = 1e4 * sum(w * ifelse(pop > 0, obs / pop, 0)),
            pop = sum(pop), taxa_bruta = 1e4 * icsap / pop, .groups = "drop") |>
  left_join(tot, by = c("mun6", "ano")) |>
  mutate(uf = substr(mun6, 1, 2))
write.csv(painel, "dados/final/painel_icsap_mun_ano.csv", row.names = FALSE)
cat("painel:", nrow(painel), "linhas,", n_distinct(painel$mun6), "municípios\n")

uf <- estr |> mutate(uf = substr(mun6, 1, 2)) |>
  group_by(uf, ano, sexo, faixa) |> summarise(obs = sum(obs), pop = sum(pop), .groups = "drop") |>
  left_join(padrao, by = c("sexo", "faixa")) |>
  group_by(uf, ano) |> summarise(icsap = sum(obs), taxa_padr = 1e4 * sum(w * obs / pop), .groups = "drop")
print(uf |> filter(ano %in% c(2015, 2019, 2021, 2025)) |> mutate(taxa_padr = round(taxa_padr)) |>
        select(-icsap) |> pivot_wider(names_from = ano, values_from = taxa_padr))
write.csv(uf, "resultados/taxas_icsap_uf_ano.csv", row.names = FALSE)
