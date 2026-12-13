# Etapas 4 e 5: descrição das ICSAP e tendência temporal (Prais-Winsten e joinpoint via segmented)
suppressPackageStartupMessages({library(arrow); library(dplyr); library(tidyr); library(prais); library(segmented); library(ggplot2)})
select <- dplyr::select
dir.create("resultados/figuras", showWarnings = FALSE)

agg <- read_parquet("dados/intermed/sih_agregado.parquet")
pop <- read_parquet("dados/intermed/pop_mun_sexo_faixa.parquet")
nomes_uf <- c("31" = "MG", "32" = "ES", "33" = "RJ", "35" = "SP")
padrao <- pop |> filter(ano == 2010) |> group_by(sexo, faixa) |> summarise(p = sum(pop), .groups = "drop") |> mutate(w = p / sum(p))

# ---------- Tabela 1: distribuição das ICSAP (2015-2025) ----------
ic <- agg |> filter(!is.na(grupo)) |> mutate(uf = nomes_uf[substr(mun6, 1, 2)])
tot <- sum(ic$n)
t_grupo <- ic |> count(grupo, wt = n) |> mutate(pct = round(100 * n / tot, 1)) |> arrange(desc(n))
t_sexo <- ic |> count(sexo, wt = n) |> mutate(pct = round(100 * n / tot, 1))
t_faixa <- ic |> mutate(faixa_l = cut(as.integer(substr(faixa, 1, 2)), c(-1, 4, 14, 39, 59, 79, Inf),
                                      labels = c("0-4", "5-14", "15-39", "40-59", "60-79", "80+"))) |>
  count(faixa_l, wt = n) |> mutate(pct = round(100 * n / tot, 1))
t_uf <- ic |> count(uf, wt = n) |> mutate(pct = round(100 * n / tot, 1))
print(t_grupo); print(t_sexo); print(t_faixa); print(t_uf)
write.csv(bind_rows(t_grupo |> mutate(variavel = "grupo", categoria = grupo),
                    t_sexo |> mutate(variavel = "sexo", categoria = sexo),
                    t_faixa |> mutate(variavel = "faixa", categoria = as.character(faixa_l)),
                    t_uf |> mutate(variavel = "uf", categoria = uf)) |> select(variavel, categoria, n, pct),
          "resultados/tabela1_distribuicao_icsap.csv", row.names = FALSE)

# ---------- Séries padronizadas (método direto) ----------
padroniza <- function(obs, chaves) {
  pp <- pop |> filter(ano >= 2015) |> mutate(uf = nomes_uf[substr(mun6, 1, 2)], serie = "Sudeste")
  den <- pp |> group_by(across(all_of(setdiff(chaves, "grupo"))), ano, sexo, faixa) |> summarise(pop = sum(pop), .groups = "drop")
  obs |> right_join(if ("grupo" %in% chaves) tidyr::crossing(den, grupo = unique(obs$grupo)) else den,
                    by = c(chaves, "ano", "sexo", "faixa")) |>
    mutate(n = coalesce(n, 0)) |> left_join(padrao, by = c("sexo", "faixa")) |>
    group_by(across(all_of(chaves)), ano) |> summarise(taxa = 1e4 * sum(w * n / pop), obs = sum(n), .groups = "drop")
}
ic$regiao <- "Sudeste"
s_reg <- padroniza(ic |> group_by(regiao, ano, sexo, faixa) |> summarise(n = sum(n), .groups = "drop") |> rename(serie = regiao), "serie")
s_uf <- padroniza(ic |> group_by(uf, ano, sexo, faixa) |> summarise(n = sum(n), .groups = "drop"), "uf") |> rename(serie = uf)
s_grp <- padroniza(ic |> group_by(regiao, grupo, ano, sexo, faixa) |> summarise(n = sum(n), .groups = "drop") |>
                     ungroup() |> select(-regiao), "grupo") |> rename(serie = grupo)
series <- bind_rows(s_reg |> mutate(tipo = "regiao"), s_uf |> mutate(tipo = "uf"), s_grp |> mutate(tipo = "grupo"))
write.csv(series, "resultados/series_taxa_padronizada.csv", row.names = FALSE)

# ---------- Prais-Winsten (log10 da taxa) ----------
apc <- function(d, anos) {
  d <- d |> filter(ano %in% anos, taxa > 0) |> mutate(y = log10(taxa))
  m <- prais_winsten(y ~ ano, data = d, index = "ano", panelwise = FALSE)
  s <- summary(m)$coefficients
  b <- s["ano", 1]; se <- s["ano", 2]; tq <- qt(0.975, nrow(d) - 2)
  data.frame(APC = (10^b - 1) * 100, li = (10^(b - tq * se) - 1) * 100, ls = (10^(b + tq * se) - 1) * 100, p = s["ano", 4])
}
pw <- list()
for (tp in unique(series$tipo)) for (s in unique(series$serie[series$tipo == tp])) for (per in c("2015-2025", "2015-2019", "2021-2025")) {
  anos <- switch(per, "2015-2025" = 2015:2025, "2015-2019" = 2015:2019, "2021-2025" = 2021:2025)
  r <- try(apc(series |> filter(serie == s), anos), silent = TRUE)
  if (!inherits(r, "try-error")) pw[[length(pw) + 1]] <- cbind(tipo = tp, serie = s, periodo = per, r)
}
pw <- bind_rows(pw) |> mutate(across(c(APC, li, ls), ~ round(.x, 2)), p = signif(p, 3),
                              tendencia = ifelse(p >= 0.05, "estacionária", ifelse(APC > 0, "crescente", "decrescente")))
print(pw |> filter(tipo != "grupo"))
write.csv(pw, "resultados/tendencia_prais_winsten.csv", row.names = FALSE)

# ---------- Joinpoint (regressão segmentada em log da taxa, 0 a 2 pontos, BIC) ----------
jp <- list()
for (s in c("Sudeste", nomes_uf)) {
  d <- series |> filter(serie == s) |> mutate(y = log(taxa))
  m0 <- lm(y ~ ano, d); best <- list(m = m0, k = 0, bic = BIC(m0))
  for (k in 1:2) {
    mk <- try(segmented(m0, seg.Z = ~ano, npsi = k, control = seg.control(n.boot = 0, it.max = 50)), silent = TRUE)
    if (!inherits(mk, "try-error") && !is.null(mk$psi) && BIC(mk) < best$bic) best <- list(m = mk, k = k, bic = BIC(mk))
  }
  if (best$k == 0) {
    ci <- confint(m0)["ano", ]
    jp[[s]] <- data.frame(serie = s, n_pontos = 0, pontos = NA, segmento = "2015-2025",
                          APC = 100 * (exp(coef(m0)["ano"]) - 1), li = 100 * (exp(ci[1]) - 1), ls = 100 * (exp(ci[2]) - 1))
  } else {
    sl <- slope(best$m)$ano; psi <- best$m$psi[, "Est."]
    lim <- c(2015, round(psi, 1), 2025)
    jp[[s]] <- data.frame(serie = s, n_pontos = best$k, pontos = paste(round(psi, 1), collapse = "; "),
                          segmento = paste(head(lim, -1), tail(lim, -1), sep = "-"),
                          APC = 100 * (exp(sl[, 1]) - 1), li = 100 * (exp(sl[, 4]) - 1), ls = 100 * (exp(sl[, 5]) - 1))
  }
}
jp <- bind_rows(jp) |> mutate(across(c(APC, li, ls), ~ round(.x, 2)))
print(jp); write.csv(jp, "resultados/tendencia_joinpoint.csv", row.names = FALSE)

# ---------- Figura ----------
g <- ggplot(series |> filter(tipo != "grupo"), aes(ano, taxa, colour = serie)) +
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf, alpha = .12) +
  geom_line(linewidth = .9) + geom_point(size = 1.6) +
  scale_x_continuous(breaks = 2015:2025) +
  labs(x = NULL, y = "Taxa padronizada de ICSAP (por 10 mil hab.)", colour = NULL,
       caption = "Padronização direta por sexo e idade (Sudeste 2010). Faixa cinza: 2020-2021.") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("resultados/figuras/fig_tendencia_icsap_uf.png", g, width = 8, height = 5, dpi = 300, bg = "white")
