# Etapa 7: modelagem multivariável (corte 2015-2025) e objetivo específico 5 (IVS × ICSAP por grupo de causa)
source("R/base_analitica.R")
suppressPackageStartupMessages({library(MASS, exclude = "select"); library(car); library(spatialreg); library(GWmodel); library(arrow); library(ggplot2)})
select <- dplyr::select
set.seed(2026)

g <- readRDS("dados/intermed/base_espacial.rds")
d <- st_drop_geometry(g)
nb <- vizinhanca(g); lw <- nb2listw(nb, style = "W")
ci <- function(m, v) { b <- coef(m)[v]; se <- sqrt(diag(vcov(m)))[v]; exp(c(b, b - 1.96 * se, b + 1.96 * se)) }

# ---------- Binomial negativa ----------
f <- O ~ ivs01 + cob10 + leit10 + urb10 + porte + offset(log(E))
nbm <- glm.nb(f, data = d)
print(vif(lm(log(smr_eb) ~ ivs01 + cob10 + leit10 + urb10 + porte, data = d)))
coefs <- data.frame(termo = names(coef(nbm)), RR = exp(coef(nbm)), li = exp(confint.default(nbm)[, 1]),
                    ls = exp(confint.default(nbm)[, 2]), p = summary(nbm)$coefficients[, 4], row.names = NULL)
print(coefs |> mutate(across(RR:ls, ~ round(.x, 3)), p = signif(p, 3)))
write.csv(coefs, "resultados/modelos_binomial_negativa.csv", row.names = FALSE)

dims <- glm.nb(O ~ I(ivs_ch / .1) + I(ivs_rt / .1) + I(ivs_infra / .1) + cob10 + leit10 + urb10 + porte + offset(log(E)), data = d)
cat("\nDimensões (modelos separados):\n")
for (v in c("ivs_ch", "ivs_rt", "ivs_infra")) {
  d$xx <- d[[v]] / .1
  m <- glm.nb(O ~ xx + cob10 + leit10 + urb10 + porte + offset(log(E)), data = d); print(round(c(v = 0, ci(m, "xx")), 3))
}
inter <- glm.nb(O ~ ivs01 * leit10 + cob10 + urb10 + porte + offset(log(E)), data = d)
cf <- summary(inter)$coefficients
efeito_leitos <- data.frame(leitos10k = c(0, 10, 20, 30)) |>
  mutate(RR_ivs = exp(cf["ivs01", 1] + cf["ivs01:leit10", 1] * leitos10k / 10))
cat("\nInteração IVS × leitos: p =", signif(cf["ivs01:leit10", 4], 3), "\n"); print(efeito_leitos)
write.csv(efeito_leitos, "resultados/modelos_interacao_ivs_leitos.csv", row.names = FALSE)

# ---------- Dependência espacial: OLS em log(O/E suavizada), LM robustos, lag e erro ----------
d$y <- log(d$smr_eb)
ols <- lm(y ~ ivs01 + cob10 + leit10 + urb10 + porte, data = d)
print(lm.morantest(ols, lw))
lmt <- lm.RStests(ols, lw, test = c("RSerr", "RSlag", "adjRSerr", "adjRSlag")); print(lmt)
lag <- lagsarlm(y ~ ivs01 + cob10 + leit10 + urb10 + porte, data = d, listw = lw)
err <- errorsarlm(y ~ ivs01 + cob10 + leit10 + urb10 + porte, data = d, listw = lw)
imp <- summary(impacts(lag, listw = lw, R = 999), zstats = TRUE)
esp <- data.frame(modelo = c("OLS", "Lag", "Erro"), AIC = c(AIC(ols), AIC(lag), AIC(err)),
                  rho_lambda = c(NA, lag$rho, err$lambda),
                  ivs_efeito = c(coef(ols)["ivs01"], coef(lag)["ivs01"], coef(err)["ivs01"]))
print(esp)
imp_tab <- data.frame(variavel = attr(imp$res$direct, "names") %||% rownames(imp$zmat),
                      direto = imp$res$direct, indireto = imp$res$indirect, total = imp$res$total,
                      p_total = imp$pzmat[, "Total"])
imp_tab$total_pct <- 100 * (exp(imp_tab$total) - 1)
print(imp_tab)
write.csv(esp, "resultados/modelos_espaciais.csv", row.names = FALSE)
write.csv(imp_tab, "resultados/modelos_impactos_lag.csv", row.names = FALSE)

# ---------- GWR (núcleo bisquare adaptativo, banda por AICc) ----------
gsp <- as(g |> mutate(y = log(smr_eb)), "Spatial")
bw <- bw.gwr(y ~ ivs01 + cob10 + leit10 + urb10, data = gsp, approach = "AICc", kernel = "bisquare", adaptive = TRUE)
gw <- gwr.basic(y ~ ivs01 + cob10 + leit10 + urb10, data = gsp, bw = bw, kernel = "bisquare", adaptive = TRUE)
ols4 <- lm(y ~ ivs01 + cob10 + leit10 + urb10, data = d)
gwr_res <- data.frame(mun6 = g$mun6, b_ivs = gw$SDF$ivs01, t_ivs = gw$SDF$ivs01_TV)
gwr_res$efeito_pct <- 100 * (exp(gwr_res$b_ivs) - 1)
gwr_res$sig <- ifelse(abs(gwr_res$t_ivs) >= 1.96, ifelse(gwr_res$b_ivs > 0, "Positivo", "Negativo"), "Não significativo")
cat("\nGWR: banda =", bw, "vizinhos; R2 GWR =", round(gw$GW.diagnostic$gw.R2, 3), "; R2 OLS =", round(summary(ols4)$r.squared, 3), "\n")
print(summary(gwr_res$efeito_pct)); print(table(gwr_res$sig))
write.csv(gwr_res, "resultados/gwr_coeficientes.csv", row.names = FALSE)
gm <- g |> left_join(gwr_res, by = "mun6")
uf_lim <- g |> group_by(uf) |> summarise(.groups = "drop")
p <- ggplot(gm) + geom_sf(aes(fill = efeito_pct), colour = NA) +
  geom_sf(data = gm |> filter(sig != "Não significativo"), fill = NA, colour = "grey15", linewidth = .08) +
  geom_sf(data = uf_lim, fill = NA, colour = "grey10", linewidth = .4) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0, name = "% por +0,1 no IVS") +
  labs(caption = "GWR (bisquare adaptativo). Contorno: coeficiente local com |t| ≥ 1,96.") + theme_void(base_size = 10) +
  theme(legend.position = "bottom")
ggsave("resultados/figuras/fig_gwr_ivs.png", p, width = 7, height = 6.5, dpi = 300, bg = "white")

# ---------- Objetivo específico 5: IVS × ICSAP por grupo de causa ----------
agg <- read_parquet("dados/intermed/sih_agregado.parquet") |> filter(!is.na(grupo))
pop <- read_parquet("dados/intermed/pop_mun_sexo_faixa.parquet") |> filter(ano >= 2015)
pop_mun <- pop |> group_by(mun6, sexo, faixa) |> summarise(pop = sum(pop), .groups = "drop")  # pessoas-ano
obs_g <- agg |> group_by(mun6, grupo, sexo, faixa) |> summarise(n = sum(n), .groups = "drop")
ref <- obs_g |> group_by(grupo, sexo, faixa) |> summarise(n = sum(n), .groups = "drop") |>
  left_join(pop_mun |> group_by(sexo, faixa) |> summarise(pop = sum(pop), .groups = "drop"), by = c("sexo", "faixa")) |>
  mutate(r = n / pop) |> select(grupo, sexo, faixa, r)
grp <- tidyr::crossing(pop_mun, grupo = unique(ref$grupo)) |> left_join(ref, by = c("grupo", "sexo", "faixa")) |>
  left_join(obs_g, by = c("mun6", "grupo", "sexo", "faixa")) |>
  group_by(mun6, grupo) |> summarise(O = sum(coalesce(n, 0L)), E = sum(r * pop), .groups = "drop")
covs <- d |> select(mun6, ivs01, ivs_ch, ivs_rt, ivs_infra, cob10, leit10, urb10, porte)
por_grupo <- list()
for (gr in sort(unique(grp$grupo))) {
  dd <- grp |> filter(grupo == gr) |> left_join(covs, by = "mun6") |> filter(E > 0)
  m <- try(glm.nb(O ~ ivs01 + cob10 + leit10 + urb10 + porte + offset(log(E)), data = dd), silent = TRUE)
  if (inherits(m, "try-error")) next
  r <- ci(m, "ivs01")
  por_grupo[[gr]] <- data.frame(grupo = gr, internacoes = sum(dd$O), RR = r[1], li = r[2], ls = r[3],
                                p = summary(m)$coefficients["ivs01", 4])
}
por_grupo <- bind_rows(por_grupo) |> mutate(p_fdr = p.adjust(p, "BH")) |> arrange(desc(internacoes))
print(por_grupo |> mutate(across(c(RR, li, ls), ~ round(.x, 3)), across(c(p, p_fdr), ~ signif(.x, 3))))
write.csv(por_grupo, "resultados/ivs_por_grupo_causa.csv", row.names = FALSE)

pf <- ggplot(por_grupo, aes(RR, reorder(grupo, RR))) + geom_vline(xintercept = 1, linetype = 2) +
  geom_errorbarh(aes(xmin = li, xmax = ls), height = .25) + geom_point(aes(colour = p_fdr < .05), size = 2) +
  scale_colour_manual(values = c("FALSE" = "grey50", "TRUE" = "#b2182b"), labels = c("FDR ≥ 0,05", "FDR < 0,05"), name = NULL) +
  labs(x = "RR por +0,1 no IVS (IC 95%)", y = NULL,
       caption = "Binomial negativa por grupo, offset do esperado por sexo e idade; ajuste por ESF, leitos, urbanização e porte.") +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave("resultados/figuras/fig_ivs_por_grupo.png", pf, width = 8, height = 6.5, dpi = 300, bg = "white")
