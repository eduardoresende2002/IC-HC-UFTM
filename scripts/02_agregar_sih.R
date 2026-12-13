# Agrega as AIH tipo 1 de residentes do Sudeste por município de residência × ano de internação ×
# sexo × faixa etária quinquenal × grupo ICSAP (NA = não ICSAP). Anos de internação 2015-2025.
suppressPackageStartupMessages({library(arrow); library(dplyr)})
source("R/lista_icsap.R")

arqs <- list.files("dados/brutos/sih", pattern = "[.]parquet$", full.names = TRUE)
cat(length(arqs), "arquivos\n")

faixas <- c(seq(0, 80, 5), Inf)
rot_faixa <- c(sprintf("%02d-%02d", seq(0, 75, 5), seq(4, 79, 5)), "80+")

agrega_um <- function(f) {
  d <- read_parquet(f, col_select = c("IDENT", "MUNIC_RES", "DT_INTER", "SEXO", "IDADE", "COD_IDADE", "DIAG_PRINC"))
  d <- d |>
    filter(IDENT == "1", substr(MUNIC_RES, 1, 2) %in% c("31", "32", "33", "35")) |>
    mutate(ano = as.integer(substr(DT_INTER, 1, 4))) |>
    filter(ano >= 2015, ano <= 2025) |>
    mutate(
      idade = as.integer(IDADE),
      idade = case_when(COD_IDADE == "4" ~ idade, COD_IDADE == "5" ~ 100L + idade,
                        COD_IDADE %in% c("0", "1", "2", "3") ~ 0L, TRUE ~ NA_integer_),
      sexo = case_when(SEXO == "1" ~ "M", SEXO %in% c("2", "3") ~ "F", TRUE ~ NA_character_),
      faixa = as.character(cut(idade, faixas, right = FALSE, labels = rot_faixa))
    )
  d$grupo <- as.character(classifica_icsap(d$DIAG_PRINC))
  d |> count(mun6 = MUNIC_RES, ano, sexo, faixa, grupo, name = "n")
}

res <- vector("list", length(arqs))
for (i in seq_along(arqs)) {
  res[[i]] <- agrega_um(arqs[i])
  if (i %% 50 == 0) cat(i, "\n")
}
agg <- bind_rows(res) |>
  group_by(mun6, ano, sexo, faixa, grupo) |>
  summarise(n = sum(n), .groups = "drop")

cat("AIH tipo 1 de residentes, 2015-2025:", sum(agg$n), "\n")
cat("sem sexo:", sum(agg$n[is.na(agg$sexo)]), " sem faixa:", sum(agg$n[is.na(agg$faixa)]), "\n")
write_parquet(agg, "dados/intermed/sih_agregado.parquet")

# Conferência por UF e ano
conf <- agg |>
  mutate(uf = substr(mun6, 1, 2)) |>
  group_by(uf, ano) |>
  summarise(internacoes = sum(n), icsap = sum(n[!is.na(grupo)]), .groups = "drop") |>
  mutate(pct_icsap = round(100 * icsap / internacoes, 1))
print(as.data.frame(conf))
write.csv(conf, "resultados/conferencia_icsap_por_residencia.csv", row.names = FALSE)
