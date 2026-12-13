# Covariáveis anuais do CNES (competência de dezembro, 2015-2025): leitos SUS e equipes de Saúde da Família
# Equipes ESF: tipos 01, 02, 03 até 2020; tipo 70 (eSF) a partir de 2021 (mudança de tipologia do Previne Brasil)
suppressPackageStartupMessages({library(read.dbc); library(dplyr)})
options(timeout = 600)
dir.create("dados/brutos/cnes", showWarnings = FALSE, recursive = TRUE)
base <- "ftp://ftp.datasus.gov.br/dissemin/publicos/CNES/200508_/Dados/"
ufs <- c("MG", "ES", "RJ", "SP"); anos <- 2015:2025

baixa <- function(sub, pref, u, a) {
  f <- sprintf("%s%s%02d12.dbc", pref, u, a %% 100)
  dest <- file.path("dados/brutos/cnes", f)
  if (!file.exists(dest)) {
    for (k in 1:4) {
      r <- try(download.file(paste0(base, sub, "/", f), dest, mode = "wb", quiet = TRUE), silent = TRUE)
      if (!inherits(r, "try-error")) break
      Sys.sleep(5 * k)
    }
  }
  dest
}

lt <- list(); ep <- list()
for (u in ufs) for (a in anos) {
  d <- read.dbc(baixa("LT", "LT", u, a), as.is = TRUE)
  lt[[paste(u, a)]] <- d |> mutate(QT_SUS = as.numeric(QT_SUS)) |>
    group_by(mun6 = substr(CODUFMUN, 1, 6)) |> summarise(leitos_sus = sum(QT_SUS, na.rm = TRUE)) |> mutate(ano = a)
  e <- read.dbc(baixa("EP", "EP", u, a), as.is = TRUE)
  tipos <- if (a <= 2020) c("01", "02", "03") else c("70")
  desat <- if ("DT_DESAT" %in% names(e)) e$DT_DESAT else rep(NA, nrow(e))
  # DT_DESAT = AAAAMM da desativação; "900001" = equipe sem desativação
  ativa <- is.na(desat) | desat %in% c("", "900001") | desat > sprintf("%d12", a)
  ep[[paste(u, a)]] <- e[ativa & sprintf("%02d", as.integer(e$TIPO_EQP)) %in% tipos, ] |>
    distinct(CODUFMUN, IDEQUIPE, .keep_all = TRUE) |>
    count(mun6 = substr(CODUFMUN, 1, 6), name = "equipes_esf") |> mutate(ano = a)
  cat(u, a, sum(lt[[paste(u, a)]]$leitos_sus), sum(ep[[paste(u, a)]]$equipes_esf), "\n")
}
cnes <- full_join(bind_rows(lt), bind_rows(ep), by = c("mun6", "ano"))
write.csv(cnes, "dados/intermed/cnes_leitos_esf.csv", row.names = FALSE)
print(cnes |> mutate(uf = substr(mun6, 1, 2)) |> group_by(uf, ano) |>
        summarise(leitos = sum(leitos_sus, na.rm = TRUE), equipes = sum(equipes_esf, na.rm = TRUE), .groups = "drop") |>
        filter(ano %in% c(2015, 2019, 2021, 2025)) |> as.data.frame())
