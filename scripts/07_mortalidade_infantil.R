# Taxa de mortalidade infantil por município de residência, 2021-2023 (triênio centrado em 2022)
# SIM (DORES, óbitos < 1 ano) / SINASC (DNRES) × 1000. Indicador do IVS-proxy 2022 (Capital Humano).
suppressPackageStartupMessages({library(read.dbc); library(dplyr)})
options(timeout = 600)
dir.create("dados/brutos/sim_sinasc", showWarnings = FALSE, recursive = TRUE)
base_do <- "ftp://ftp.datasus.gov.br/dissemin/publicos/SIM/CID10/DORES/"
base_dn <- "ftp://ftp.datasus.gov.br/dissemin/publicos/SINASC/1996_/Dados/DNRES/"
ufs <- c("MG", "ES", "RJ", "SP"); anos <- 2021:2023

baixa <- function(url) {
  dest <- file.path("dados/brutos/sim_sinasc", basename(url))
  if (!file.exists(dest)) download.file(url, dest, mode = "wb", quiet = TRUE)
  dest
}

obitos <- list(); nasc <- list()
for (u in ufs) for (a in anos) {
  d <- read.dbc(baixa(sprintf("%sDO%s%d.dbc", base_do, u, a)), as.is = TRUE)
  # IDADE: 1º dígito = unidade (0 min, 1 h, 2 dias, 3 meses, 4 anos, 5 >100 anos)
  inf <- d[substr(d$IDADE, 1, 1) %in% c("0", "1", "2", "3"), ]
  obitos[[paste(u, a)]] <- count(inf, mun6 = substr(CODMUNRES, 1, 6), name = "obitos_inf")
  n <- read.dbc(baixa(sprintf("%sDN%s%d.dbc", base_dn, u, a)), as.is = TRUE)
  nasc[[paste(u, a)]] <- count(n, mun6 = substr(CODMUNRES, 1, 6), name = "nascidos")
  cat(u, a, nrow(inf), nrow(n), "\n")
}
ob <- bind_rows(obitos) |> group_by(mun6) |> summarise(obitos_inf = sum(obitos_inf))
nv <- bind_rows(nasc) |> group_by(mun6) |> summarise(nascidos = sum(nascidos))
tmi <- full_join(nv, ob, by = "mun6") |>
  filter(substr(mun6, 1, 2) %in% c("31", "32", "33", "35")) |>
  mutate(obitos_inf = coalesce(obitos_inf, 0L), nascidos = coalesce(nascidos, 0L),
         tmi = 1000 * obitos_inf / nascidos)
cat("municípios:", nrow(tmi), " TMI Sudeste:", round(1000 * sum(tmi$obitos_inf) / sum(tmi$nascidos), 1), "\n")
write.csv(tmi, "dados/intermed/mortalidade_infantil_2021_2023.csv", row.names = FALSE)
