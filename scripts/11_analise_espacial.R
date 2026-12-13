# Etapa 6: análise espacial exploratória (período 2015-2025)
# Razão O/E (padronização indireta) suavizada por Bayes empírico local; Moran global, LISA e Getis-Ord Gi*.
source("R/base_analitica.R")
suppressPackageStartupMessages({library(ggplot2); library(patchwork)})
set.seed(2026)

pan <- le_painel(); cs <- corte(pan)
g <- le_malha() |> select(mun6, geom) |> inner_join(cs, by = "mun6")
stopifnot(nrow(g) == 1668)
nb <- vizinhanca(g); lw <- nb2listw(nb, style = "W")
cat("municípios sem vizinho corrigidos:", sum(card(poly2nb(g)) == 0), "\n")

g$smr_eb <- EBlocal(g$O, g$E, nb)$est
g$taxa_eb <- 1e4 * g$smr_eb * sum(g$O) / sum(g$pop * 11)   # escala de taxa média anual (referência)

vars <- c(icsap_eb = "smr_eb", ivs = "ivs", ivs_capital_humano = "ivs_ch", ivs_renda_trabalho = "ivs_rt", ivs_infraestrutura = "ivs_infra")
mor <- do.call(rbind, lapply(names(vars), function(n) {
  m <- moran.mc(g[[vars[n]]], lw, nsim = 999)
  data.frame(variavel = n, I = round(m$statistic, 3), p = m$p.value)
}))
print(mor); write.csv(mor, "resultados/moran_global.csv", row.names = FALSE)

lisa_cat <- function(x) {
  lm <- localmoran_perm(x, lw, nsim = 999)
  z <- as.numeric(scale(x)); lz <- lag.listw(lw, z); p <- lm[, "Pr(z != E(Ii)) Sim"]
  out <- ifelse(p >= 0.05, "Não significativo",
         ifelse(z > 0 & lz > 0, "Alto-Alto", ifelse(z < 0 & lz < 0, "Baixo-Baixo", ifelse(z > 0, "Alto-Baixo", "Baixo-Alto"))))
  factor(out, levels = c("Alto-Alto", "Baixo-Baixo", "Alto-Baixo", "Baixo-Alto", "Não significativo"))
}
g$lisa_icsap <- lisa_cat(g$smr_eb)
g$lisa_ivs <- lisa_cat(g$ivs)
gi <- localG_perm(g$smr_eb, nb2listw(include.self(nb), style = "B"), nsim = 999)
pg <- attr(gi, "internals")[, "Pr(z != E(Gi)) Sim"]
g$gi <- factor(ifelse(pg >= 0.05, "Não significativo", ifelse(as.numeric(gi) > 0, "Ponto quente", "Ponto frio")),
               levels = c("Ponto quente", "Ponto frio", "Não significativo"))

print(table(g$lisa_icsap, g$uf)); print(table(g$gi))
cat("Alto-Alto de ICSAP que também são Alto-Alto de IVS:", sum(g$lisa_icsap == "Alto-Alto" & g$lisa_ivs == "Alto-Alto"),
    "de", sum(g$lisa_icsap == "Alto-Alto"), "\n")
write.csv(st_drop_geometry(g) |> select(mun6, nome, O, E, smr, smr_eb, ivs, lisa_icsap, lisa_ivs, gi),
          "resultados/espacial_municipios.csv", row.names = FALSE)

# Mapas
uf_lim <- g |> group_by(uf) |> summarise(.groups = "drop")
cores_lisa <- c("Alto-Alto" = "#b2182b", "Baixo-Baixo" = "#2166ac", "Alto-Baixo" = "#f4a582", "Baixo-Alto" = "#92c5de", "Não significativo" = "grey92")
base_map <- function(p) p + geom_sf(data = uf_lim, fill = NA, colour = "grey20", linewidth = .35) + theme_void(base_size = 10) +
  theme(legend.position = "bottom", legend.title = element_blank())
m1 <- base_map(ggplot(g) + geom_sf(aes(fill = smr_eb), colour = NA) +
  scale_fill_distiller(palette = "YlOrRd", direction = 1, name = NULL) + ggtitle("A. Razão O/E de ICSAP suavizada (BE local)"))
m2 <- base_map(ggplot(g) + geom_sf(aes(fill = ivs), colour = NA) +
  scale_fill_distiller(palette = "Purples", direction = 1, name = NULL) + ggtitle("B. IVS 2010"))
m3 <- base_map(ggplot(g) + geom_sf(aes(fill = lisa_icsap), colour = NA) + scale_fill_manual(values = cores_lisa) + ggtitle("C. LISA — ICSAP"))
m4 <- base_map(ggplot(g) + geom_sf(aes(fill = lisa_ivs), colour = NA) + scale_fill_manual(values = cores_lisa) + ggtitle("D. LISA — IVS"))
ggsave("resultados/figuras/fig_mapas_espacial.png", (m1 | m2) / (m3 | m4), width = 11, height = 10, dpi = 300, bg = "white")
saveRDS(g, "dados/intermed/base_espacial.rds")
