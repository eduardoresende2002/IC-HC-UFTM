# Análise de sensibilidade: IVS 2010 (oficial) × IVS-proxy 2022 (Censo 2022) como exposição
# Desfecho: ICSAP observadas (soma do período) com offset do esperado por sexo e idade (padronização indireta).
# Ajuste: cobertura de ESF, leitos SUS/10 mil hab., urbanização (2010) e porte populacional.
suppressPackageStartupMessages({library(dplyr); library(MASS, exclude = "select"); library(sf); library(spdep); library(spatialreg)})

painel <- read.csv("dados/final/painel_icsap_mun_ano.csv", colClasses = c(mun6 = "character"))
cnes <- read.csv("dados/intermed/cnes_leitos_esf.csv", colClasses = c(mun6 = "character"))
ivs <- read.csv("dados/final/ivs_2010_e_proxy_2022_sudeste.csv", colClasses = c(mun6 = "character", mun7 = "character"))

pan <- painel |> left_join(cnes, by = c("mun6", "ano")) |>
  mutate(leitos_sus = coalesce(leitos_sus, 0), equipes_esf = coalesce(equipes_esf, 0),
         cob_esf = pmin(100, 100 * equipes_esf * 3450 / pop), leitos10k = 1e4 * leitos_sus / pop)

corte <- function(anos) {
  pan |> filter(ano %in% anos) |> group_by(mun6) |>
    summarise(O = sum(icsap), E = sum(esperado), cob_esf = mean(cob_esf), leitos10k = mean(leitos10k),
              pop = mean(pop), .groups = "drop") |>
    left_join(ivs, by = "mun6") |>
    mutate(porte = cut(pop, c(0, 1e4, 2e4, 5e4, 1e5, Inf), right = FALSE,
                       labels = c("<10 mil", "10-20 mil", "20-50 mil", "50-100 mil", ">=100 mil")),
           ivsp22_sem_infra = (dim_ch22 + dim_rt22) / 2, ivsp10_sem_infra = (dim_ch10 + dim_rt10) / 2,
           cob10 = cob_esf / 10, leit10 = leitos10k / 10, urb10 = urbanizacao / 10)
}

expos <- c("IVS 2010 oficial" = "ivs", "Proxy 2010 (12 indicadores)" = "ivsp10",
           "Proxy 2022 (Censo 2022)" = "ivsp22", "Proxy 2010 sem Infraestrutura" = "ivsp10_sem_infra",
           "Proxy 2022 sem Infraestrutura" = "ivsp22_sem_infra")
dims <- c("Infraestrutura 2010" = "ivs_infra", "Capital Humano 2010" = "ivs_ch", "Renda e Trabalho 2010" = "ivs_rt",
          "Infraestrutura 2022" = "dim_infra22", "Capital Humano 2022" = "dim_ch22", "Renda e Trabalho 2022" = "dim_rt22")

ajusta <- function(d, x, interacao = FALSE) {
  d$x <- d[[x]] / 0.1                       # efeito por +0,1 no índice
  d$xz <- (d[[x]] - mean(d[[x]])) / sd(d[[x]])  # efeito por +1 desvio-padrão
  f <- O ~ x + cob10 + leit10 + urb10 + porte + offset(log(E))
  m <- glm.nb(f, data = d)
  mz <- glm.nb(update(f, . ~ . - x + xz), data = d)
  out <- data.frame(RR_0.1 = exp(coef(m)["x"]), li = exp(confint.default(m)["x", 1]), ls = exp(confint.default(m)["x", 2]),
                    RR_dp = exp(coef(mz)["xz"]), li_dp = exp(confint.default(mz)["xz", 1]), ls_dp = exp(confint.default(mz)["xz", 2]),
                    p = summary(m)$coefficients["x", 4], AIC = AIC(m))
  if (interacao) {
    mi <- glm.nb(O ~ x * leit10 + cob10 + urb10 + porte + offset(log(E)), data = d)
    cf <- summary(mi)$coefficients
    out$RR_sem_leito <- exp(cf["x", 1]); out$p_interacao <- cf["x:leit10", 4]
    out$RR_mais10leitos <- exp(cf["x", 1] + cf["x:leit10", 1])
  }
  out
}
tabela <- function(d, lista, inter = FALSE) {
  r <- do.call(rbind, lapply(lista, function(x) ajusta(d, x, inter)))
  cbind(exposicao = names(lista), round(r, 4), row.names = NULL)
}

periodos <- list("2015-2025" = 2015:2025, "2015-2019" = 2015:2019, "2022-2025" = 2022:2025)
res <- list(); res_dim <- list()
for (p in names(periodos)) {
  d <- corte(periodos[[p]])
  res[[p]] <- cbind(periodo = p, tabela(d, expos, inter = TRUE))
  res_dim[[p]] <- cbind(periodo = p, tabela(d, dims))
}
res <- do.call(rbind, res); res_dim <- do.call(rbind, res_dim)
cat("\n=== Binomial negativa: efeito do índice (RR por +0,1 e por +1 DP) ===\n"); print(res)
cat("\n=== Dimensões ===\n"); print(res_dim)
write.csv(res, "resultados/sensibilidade_ivs_modelos_nb.csv", row.names = FALSE)
write.csv(res_dim, "resultados/sensibilidade_ivs_dimensoes_nb.csv", row.names = FALSE)

# Correlação bruta com a razão O/E do período
d <- corte(2015:2025); d$smr <- d$O / d$E
cr <- sapply(c(expos, dims), function(x) round(cor(d[[x]], d$smr, method = "spearman"), 3))
print(cr)

# ---------------- Modelo espacial (lag) no período 2015-2025 -----------------
malha <- do.call(rbind, lapply(c("MG", "ES", "RJ", "SP"), function(u) geobr::read_municipality(code_muni = u, year = 2020, showProgress = FALSE))) |>
  mutate(mun6 = substr(as.character(code_muni), 1, 6))
d <- malha |> inner_join(corte(2015:2025), by = "mun6")
stopifnot(nrow(d) == 1668)
nb <- poly2nb(d, queen = TRUE)
ilhas <- which(card(nb) == 0)
if (length(ilhas)) {  # liga municípios sem vizinho (ilhas) ao mais próximo
  cen <- st_coordinates(st_centroid(st_geometry(d)))
  for (i in ilhas) { j <- order(sqrt(colSums((t(cen) - cen[i, ])^2)))[2]; nb[[i]] <- as.integer(j); nb[[j]] <- sort(unique(c(nb[[j]], i))) }
}
lw <- nb2listw(nb, style = "W")
d$y <- log((d$O + 0.5) / d$E)
esp <- list()
for (x in c("ivs", "ivsp22", "ivsp22_sem_infra")) {
  d$x <- d[[x]] / 0.1
  ml <- lagsarlm(y ~ x + cob10 + leit10 + urb10 + porte, data = st_drop_geometry(d), listw = lw)
  im <- summary(impacts(ml, listw = lw, R = 500), zstats = TRUE)
  esp[[x]] <- data.frame(exposicao = x, rho = round(ml$rho, 3), AIC = round(AIC(ml), 1),
                         impacto_total_pct = round(100 * (exp(im$res$total[1]) - 1), 1),
                         p_total = signif(im$pzmat[1, "Total"], 3))
}
esp <- do.call(rbind, esp); print(esp)
write.csv(esp, "resultados/sensibilidade_ivs_modelo_lag.csv", row.names = FALSE)

# Moran global
mor <- sapply(c(ivs = "ivs", ivsp22 = "ivsp22"), function(x) moran.mc(d[[x]], lw, 999)$statistic)
print(round(mor, 3))
