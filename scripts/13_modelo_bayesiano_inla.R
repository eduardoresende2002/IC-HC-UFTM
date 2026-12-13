# Etapa 8: modelo bayesiano espaço-temporal (INLA) no painel município-ano 2015-2025
# O_it ~ Poisson(E_it θ_it); log θ = β·X + BYM2(espaço) + RW1(tempo) [+ interação espaço-tempo tipo I]
source("R/base_analitica.R")
suppressPackageStartupMessages({library(INLA); library(ggplot2); library(patchwork)})
inla.setOption(num.threads = "4:1")

g <- readRDS("dados/intermed/base_espacial.rds")
nb <- vizinhanca(g)
grafo <- "dados/intermed/sudeste.graph"; nb2INLA(grafo, nb)
idx <- data.frame(mun6 = g$mun6, area = seq_len(nrow(g)))

pan <- le_painel() |> inner_join(idx, by = "mun6") |>
  mutate(tempo = ano - 2014, tempo2 = tempo, area2 = area, at = seq_len(n()),
         ivs01 = ivs / 0.1, cob10 = cob_esf / 10, leit10 = leitos10k / 10, urb10 = urbanizacao / 10)
stopifnot(nrow(pan) == 1668 * 11)

pc <- list(prec = list(prior = "pc.prec", param = c(1, 0.01)))
pcphi <- list(prec = pc$prec, phi = list(prior = "pc", param = c(0.5, 2 / 3)))
fx <- icsap ~ ivs01 + cob10 + leit10 + urb10
modelos <- list(
  M0 = update(fx, . ~ . + f(area, model = "bym2", graph = grafo, scale.model = TRUE, hyper = pcphi) +
                f(tempo, model = "rw1", scale.model = TRUE, hyper = pc)),
  M1_NB = update(fx, . ~ . + f(area, model = "bym2", graph = grafo, scale.model = TRUE, hyper = pcphi) +
                   f(tempo, model = "rw1", scale.model = TRUE, hyper = pc)),
  M2 = update(fx, . ~ . + f(area, model = "bym2", graph = grafo, scale.model = TRUE, hyper = pcphi) +
                f(tempo, model = "rw1", scale.model = TRUE, hyper = pc) + f(at, model = "iid", hyper = pc)),
  M3_IVSxLeitos = update(fx, . ~ . + ivs01:leit10 + f(area, model = "bym2", graph = grafo, scale.model = TRUE, hyper = pcphi) +
                           f(tempo, model = "rw1", scale.model = TRUE, hyper = pc) + f(at, model = "iid", hyper = pc))
)
ajustes <- list()
for (n in names(modelos)) {
  t0 <- Sys.time()
  ajustes[[n]] <- inla(modelos[[n]], family = ifelse(n == "M1_NB", "nbinomial", "poisson"), data = pan, E = esperado,
                       control.compute = list(dic = TRUE, waic = TRUE, cpo = FALSE),
                       control.predictor = list(compute = FALSE), control.inla = list(strategy = "simplified.laplace"))
  cat(n, "ok em", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
}
comp <- data.frame(modelo = names(ajustes),
                   DIC = sapply(ajustes, function(m) m$dic$dic), pD = sapply(ajustes, function(m) m$dic$p.eff),
                   WAIC = sapply(ajustes, function(m) m$waic$waic))
print(comp); write.csv(comp, "resultados/inla_comparacao.csv", row.names = FALSE)

fixos <- do.call(rbind, lapply(names(ajustes), function(n) {
  f <- ajustes[[n]]$summary.fixed
  data.frame(modelo = n, termo = rownames(f), RR = exp(f[, "0.5quant"]), li = exp(f[, "0.025quant"]), ls = exp(f[, "0.975quant"]))
}))
print(fixos |> filter(termo != "(Intercept)") |> mutate(across(RR:ls, ~ round(.x, 3))))
write.csv(fixos, "resultados/inla_efeitos_fixos.csv", row.names = FALSE)
hip <- ajustes$M2$summary.hyperpar; print(hip)
write.csv(data.frame(parametro = rownames(hip), hip, row.names = NULL), "resultados/inla_hiperparametros.csv", row.names = FALSE)

# Efeito temporal comum e risco espacial residual (M2)
m <- ajustes$M2
tt <- m$summary.random$tempo |> transmute(ano = ID + 2014, RR = exp(`0.5quant`), li = exp(`0.025quant`), ls = exp(`0.975quant`))
write.csv(tt, "resultados/inla_efeito_temporal.csv", row.names = FALSE); print(tt)
sp <- m$summary.random$area[seq_len(nrow(g)), ]
g$rr_espacial <- exp(sp$`0.5quant`)
g$prob_excesso <- sapply(m$marginals.random$area[seq_len(nrow(g))], function(mg) 1 - inla.pmarginal(0, mg))
uf_lim <- le_ufs()
p1 <- ggplot(g) + geom_sf(aes(fill = rr_espacial), colour = NA) + geom_sf(data = uf_lim, fill = NA, colour = "grey10", linewidth = .4) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 1, trans = "log", name = "RR espacial",
                       breaks = c(.5, 1, 2), labels = c("0,5", "1", "2")) + recorte() + theme_void(base_size = 10) + theme(legend.position = "bottom") +
  ggtitle("A. Risco relativo espacial residual (M2)")
p2 <- ggplot(g) + geom_sf(aes(fill = prob_excesso), colour = NA) + geom_sf(data = uf_lim, fill = NA, colour = "grey10", linewidth = .4) +
  scale_fill_distiller(palette = "RdYlBu", direction = -1, limits = c(0, 1), name = "P(RR > 1)") +
  recorte() + theme_void(base_size = 10) + theme(legend.position = "bottom") + ggtitle("B. Probabilidade posterior de excesso")
p3 <- ggplot(tt, aes(ano, RR)) + geom_hline(yintercept = 1, linetype = 2) + geom_ribbon(aes(ymin = li, ymax = ls), alpha = .2) +
  geom_line() + geom_point() + scale_x_continuous(breaks = 2015:2025) + labs(x = NULL, y = "RR temporal (RW1)") +
  theme_minimal(base_size = 10) + ggtitle("C. Efeito temporal comum")
ggsave("resultados/figuras/fig_inla.png", (p1 | p2) / p3 + plot_layout(heights = c(2, 1)), width = 11, height = 10, dpi = 300, bg = "white")
write.csv(st_drop_geometry(g) |> select(mun6, nome, rr_espacial, prob_excesso), "resultados/inla_risco_espacial.csv", row.names = FALSE)
