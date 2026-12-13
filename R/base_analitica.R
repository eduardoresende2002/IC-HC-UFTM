# Funções comuns às análises: painel município-ano com covariáveis, corte transversal e vizinhança.
suppressPackageStartupMessages({library(dplyr); library(sf); library(spdep)})

le_painel <- function() {
  painel <- read.csv("dados/final/painel_icsap_mun_ano.csv", colClasses = c(mun6 = "character", uf = "character"))
  cnes <- read.csv("dados/intermed/cnes_leitos_esf.csv", colClasses = c(mun6 = "character"))
  ivs <- read.csv("dados/final/ivs_2010_e_proxy_2022_sudeste.csv", colClasses = c(mun6 = "character", mun7 = "character"))
  painel |> left_join(cnes, by = c("mun6", "ano")) |>
    mutate(leitos_sus = coalesce(leitos_sus, 0), equipes_esf = coalesce(equipes_esf, 0),
           cob_esf = pmin(100, 100 * equipes_esf * 3450 / pop), leitos10k = 1e4 * leitos_sus / pop) |>
    left_join(ivs, by = "mun6")
}

# Corte transversal do período: O e E somados; covariáveis em média; porte pela população média
corte <- function(pan, anos = 2015:2025) {
  fixas <- c("mun7", "nome", "ivs", "ivs_infra", "ivs_ch", "ivs_rt", "ivsp22", "dim_infra22", "dim_ch22", "dim_rt22",
             "idhm", "gini", "renda_pc", "urbanizacao")
  pan |> filter(ano %in% anos) |> group_by(mun6) |>
    summarise(O = sum(icsap), E = sum(esperado), cob_esf = mean(cob_esf), leitos10k = mean(leitos10k),
              pop = mean(pop), across(all_of(fixas), first), .groups = "drop") |>
    mutate(uf = substr(mun6, 1, 2), smr = O / E,
           porte = cut(pop, c(0, 1e4, 2e4, 5e4, 1e5, Inf), right = FALSE,
                       labels = c("<10 mil", "10-20 mil", "20-50 mil", "50-100 mil", ">=100 mil")),
           ivs01 = ivs / 0.1, cob10 = cob_esf / 10, leit10 = leitos10k / 10, urb10 = urbanizacao / 10)
}

# Malha municipal 2020 (geobr) dos 4 estados, na ordem dos dados
le_malha <- function() {
  arq <- "dados/intermed/malha_sudeste_2020.gpkg"
  if (!file.exists(arq)) {
    m <- do.call(rbind, lapply(c("MG", "ES", "RJ", "SP"), function(u)
      geobr::read_municipality(code_muni = u, year = 2020, showProgress = FALSE)))
    st_write(m, arq, quiet = TRUE)
  }
  st_read(arq, quiet = TRUE) |> mutate(mun6 = substr(as.character(code_muni), 1, 6))
}

# Vizinhança rainha; municípios sem vizinho (ilhas) ligados ao mais próximo pelo centroide
vizinhanca <- function(g) {
  nb <- poly2nb(g, queen = TRUE)
  cen <- st_coordinates(suppressWarnings(st_centroid(st_geometry(g))))
  for (i in which(card(nb) == 0)) {
    j <- order(sqrt(colSums((t(cen) - cen[i, ])^2)))[2]
    nb[[i]] <- as.integer(j); nb[[j]] <- sort(unique(c(nb[[j]][nb[[j]] != 0], i)))
  }
  nb
}

# Limites estaduais (geobr) e recorte do mapa sem as ilhas oceânicas (Trindade e Martim Vaz, ES)
le_ufs <- function() {
  arq <- "dados/intermed/ufs_sudeste_2020.gpkg"
  if (!file.exists(arq)) {
    u <- geobr::read_state(code_state = "all", year = 2020, showProgress = FALSE)
    st_write(u[u$code_state %in% c(31, 32, 33, 35), ], arq, quiet = TRUE)
  }
  st_read(arq, quiet = TRUE)
}
recorte <- function() ggplot2::coord_sf(xlim = c(-53.2, -39.6), ylim = c(-25.4, -14.2), expand = FALSE)
