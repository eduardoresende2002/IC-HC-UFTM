# IVS 2010 (Atlas/Ipea) e IVS-proxy 2022 (Censo 2022 + SIM/SINASC 2021-2023) para os 1.668 municípios do Sudeste.
#
# O IVS oficial tem 16 indicadores. O Censo 2022 (com o que o IBGE já divulgou por município) permite
# aproximar 12 deles. O proxy usa o MESMO conjunto reduzido e o MESMO método nos dois anos:
#   - cada indicador é normalizado por min-máx entre os municípios do Sudeste (0 = melhor, 1 = pior);
#   - cada dimensão é a média simples dos seus indicadores;
#   - o índice é a média das 3 dimensões.
# Assim é possível (1) validar o conjunto reduzido contra o IVS 2010 oficial e (2) comparar 2010 × 2022.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(arrow)})

num <- function(x) as.numeric(gsub(",", ".", ifelse(x %in% c("-", "..", "...", "X", ""), "0", x)))

# ---------------- IVS 2010 oficial -----------------
ivs_raw <- read.csv("dados/intermed/ivs_2010_sudeste_bruto.csv", colClasses = "character", encoding = "UTF-8")
ivs_raw <- ivs_raw[ivs_raw$udh == "geral", ]
ind10 <- c("t_sem_agua_esgoto", "t_sem_lixo", "t_vulner_mais1h",
           "t_mort1", "t_c0a5_fora", "t_c6a14_fora", "t_m10a17_filho", "t_analf_15m",
           "t_vulner", "t_desocup18m", "t_p18m_fundin_informal", "t_atividade10a14")
ivs10 <- ivs_raw |>
  transmute(mun7 = municipio, mun6 = substr(municipio, 1, 6), nome = nome_municipio_uf,
            ivs = num(ivs), ivs_infra = num(ivs_infraestrutura_urbana), ivs_ch = num(ivs_capital_humano),
            ivs_rt = num(ivs_renda_e_trabalho), idhm = num(idhm), gini = num(i_gini), renda_pc = num(renda_per_capita),
            across(all_of(ind10), num))
stopifnot(nrow(ivs10) == 1668, !anyNA(ivs10$ivs))

# ---------------- Censo 2022 -----------------
le <- function(n) {
  d <- read.csv(file.path("dados/brutos/censo2022", paste0(n, ".csv")), colClasses = "character",
                check.names = FALSE, encoding = "UTF-8")
  names(d)[names(d) == "Município (Código)"] <- "mun7"
  d$V <- num(d$Valor); d
}
col <- function(d, padrao) d[[grep(padrao, names(d), value = TRUE)[1]]]

esg <- le("esgoto"); esg$cat <- col(esg, "esgotamento sanitário \\(Código\\)")
esg <- esg |> group_by(mun7) |>
  summarise(c_esgoto = 100 * sum(V[cat %in% c("72113", "92858", "72114", "72115", "92861")]) / sum(V[cat == "46292"]))

lix <- le("lixo"); lix$cat <- col(lix, "Destino do lixo \\(Código\\)")
lix <- lix |> group_by(mun7) |> summarise(c_lixo = 100 * (1 - sum(V[cat == "2520"]) / sum(V[cat == "10972"])))

des <- le("deslocamento"); des$t <- col(des, "deslocamento.*\\(Código\\)"); des$r <- col(des, "rendimento.*\\(Código\\)")
des <- des |> group_by(mun7) |>
  summarise(c_vulner_mais1h = 100 * sum(V[t %in% c("19432", "79191", "79192") & r %in% c("9681", "9682", "9692")]) /
              sum(V[t == "31609" & r == "9680"]))

alf <- le("alfabetizacao") |> transmute(mun7, c_analf_15m = 100 - V)

pop22 <- foreign::read.dbf("dados/brutos/pop/POP22.dbf", as.is = TRUE); names(pop22) <- toupper(names(pop22))
pop22 <- pop22 |> filter(substr(COD_MUN, 1, 2) %in% c("31", "32", "33", "35")) |>
  mutate(mun6 = substr(COD_MUN, 1, 6), idade = as.integer(IDADE))
p03 <- pop22 |> filter(idade <= 3) |> group_by(mun6) |> summarise(p03 = sum(POP))
p45 <- pop22 |> filter(idade %in% 4:5) |> group_by(mun6) |> summarise(p45 = sum(POP))
f1217 <- pop22 |> filter(idade %in% 12:17, SEXO == "2") |> group_by(mun6) |> summarise(f1217 = sum(POP))

fre <- le("freq_escolar"); fre$g <- col(fre, "Grupo de idade \\(Código\\)")
fre <- fre |> select(mun7, g, V) |> pivot_wider(names_from = g, values_from = V) |>
  mutate(mun6 = substr(mun7, 1, 6)) |> left_join(p03, by = "mun6") |> left_join(p45, by = "mun6") |>
  transmute(mun7, c_c0a5_fora = 100 - (`99749` * p03 + `47813` * p45) / (p03 + p45),
            c_c6a14_fora = 100 - `31615`)

mae <- le("maes_jovens") |> group_by(mun7) |> summarise(maes = sum(V)) |>
  mutate(mun6 = substr(mun7, 1, 6)) |> left_join(f1217, by = "mun6") |>
  transmute(mun7, c_m12a17_filho = 100 * maes / f1217)

# TMI bruta de municípios pequenos é muito instável (poucos nascimentos): suaviza por Bayes empírico global
# (Marshall), como o Atlas faz com estimativas indiretas para 2010.
tmi <- read.csv("dados/intermed/mortalidade_infantil_2021_2023.csv", colClasses = c(mun6 = "character")) |>
  filter(nascidos > 0)
tmi$c_mort1 <- 1000 * spdep::EBest(tmi$obitos_inf, tmi$nascidos)$estmm
tmi <- tmi |> transmute(mun6, c_mort1, c_mort1_bruta = tmi)

ren <- le("renda_classes"); ren$cl <- col(ren, "rendimento.*\\(Código\\)")
ren <- ren |> group_by(mun7) |>
  summarise(c_vulner = 100 * sum(V[cl %in% c("9681", "9682", "9692")]) / sum(V[cl == "9680"]))

ft <- le("forca_trabalho"); ft$c <- col(ft, "força de trabalho.*\\(Código\\)")
ft <- ft |> group_by(mun7) |> summarise(c_desocup14m = 100 * sum(V[c == "32446"]) / sum(V[c == "32386"]))

inf <- le("informalidade"); inf$c <- col(inf, "contribuição.*\\(Código\\)")
inf <- inf |> group_by(mun7) |> summarise(c_informal = 100 * sum(V[c == "15351"]) / sum(V[c == "15349"]))

oc <- le("ocupacao_10a13"); oc$c <- col(oc, "Situação de ocupação.*\\(Código\\)")
oc <- oc |> group_by(mun7) |> summarise(c_atividade10a13 = 100 * sum(V[c == "100440"]) / sum(V[c == "100543"]))

c22 <- esg |> full_join(lix, by = "mun7") |> full_join(des, by = "mun7") |> full_join(alf, by = "mun7") |>
  full_join(fre, by = "mun7") |> full_join(mae, by = "mun7") |> full_join(ren, by = "mun7") |>
  full_join(ft, by = "mun7") |> full_join(inf, by = "mun7") |> full_join(oc, by = "mun7") |>
  mutate(mun6 = substr(mun7, 1, 6)) |> left_join(tmi, by = "mun6")

# ---------------- Índices -----------------
mm <- function(x) (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
indice <- function(d, infra, ch, rt, suf) {
  n <- function(v) sapply(d[v], mm)
  d[[paste0("dim_infra", suf)]] <- rowMeans(n(infra), na.rm = TRUE)
  d[[paste0("dim_ch", suf)]] <- rowMeans(n(ch), na.rm = TRUE)
  d[[paste0("dim_rt", suf)]] <- rowMeans(n(rt), na.rm = TRUE)
  d[[paste0("ivsp", suf)]] <- (d[[paste0("dim_infra", suf)]] + d[[paste0("dim_ch", suf)]] + d[[paste0("dim_rt", suf)]]) / 3
  d
}
ivs10 <- indice(ivs10, ind10[1:3], ind10[4:8], ind10[9:12], "10")
c22 <- indice(c22, c("c_esgoto", "c_lixo", "c_vulner_mais1h"),
              c("c_mort1", "c_c0a5_fora", "c_c6a14_fora", "c_m12a17_filho", "c_analf_15m"),
              c("c_vulner", "c_desocup14m", "c_informal", "c_atividade10a13"), "22")

base <- ivs10 |> left_join(c22 |> select(-mun7), by = "mun6")
cat("faltantes no proxy 2022:", sum(is.na(base$ivsp22)), "\n")
print(colSums(is.na(base[grep("^c_", names(base))])))

# Validação e comparação
sp <- function(a, b) round(cor(a, b, method = "spearman", use = "complete.obs"), 3)
pe <- function(a, b) round(cor(a, b, use = "complete.obs"), 3)
val <- data.frame(
  comparacao = c("IVS 2010 oficial × proxy 2010 (12 indicadores)",
                 "Infraestrutura 2010 oficial × proxy 2010", "Capital Humano 2010 oficial × proxy 2010",
                 "Renda e Trabalho 2010 oficial × proxy 2010",
                 "IVS 2010 oficial × proxy 2022", "Proxy 2010 × proxy 2022",
                 "Infraestrutura proxy 2010 × 2022", "Capital Humano proxy 2010 × 2022", "Renda e Trabalho proxy 2010 × 2022",
                 "% pobres (≤1/2 SM) 2010 × 2022", "Analfabetismo 15+ 2010 × 2022", "Mortalidade infantil 2010 × 2021-23"),
  pearson = c(pe(base$ivs, base$ivsp10), pe(base$ivs_infra, base$dim_infra10), pe(base$ivs_ch, base$dim_ch10),
              pe(base$ivs_rt, base$dim_rt10), pe(base$ivs, base$ivsp22), pe(base$ivsp10, base$ivsp22),
              pe(base$dim_infra10, base$dim_infra22), pe(base$dim_ch10, base$dim_ch22), pe(base$dim_rt10, base$dim_rt22),
              pe(base$t_vulner, base$c_vulner), pe(base$t_analf_15m, base$c_analf_15m), pe(base$t_mort1, base$c_mort1)),
  spearman = c(sp(base$ivs, base$ivsp10), sp(base$ivs_infra, base$dim_infra10), sp(base$ivs_ch, base$dim_ch10),
               sp(base$ivs_rt, base$dim_rt10), sp(base$ivs, base$ivsp22), sp(base$ivsp10, base$ivsp22),
               sp(base$dim_infra10, base$dim_infra22), sp(base$dim_ch10, base$dim_ch22), sp(base$dim_rt10, base$dim_rt22),
               sp(base$t_vulner, base$c_vulner), sp(base$t_analf_15m, base$c_analf_15m), sp(base$t_mort1, base$c_mort1)))
print(val)
write.csv(val, "resultados/ivs_validacao_proxy.csv", row.names = FALSE)

# Mudança 2010 → 2022 nos indicadores comparáveis (medianas por UF)
mud <- base |> mutate(uf = substr(mun6, 1, 2)) |> group_by(uf) |>
  summarise(pobres_2010 = median(t_vulner), pobres_2022 = median(c_vulner, na.rm = TRUE),
            analf_2010 = median(t_analf_15m), analf_2022 = median(c_analf_15m, na.rm = TRUE),
            tmi_2010 = median(t_mort1), tmi_2022 = median(c_mort1, na.rm = TRUE),
            sem_lixo_2010 = median(t_sem_lixo), sem_lixo_2022 = median(c_lixo, na.rm = TRUE))
print(as.data.frame(mud))
write.csv(mud, "resultados/ivs_mudanca_2010_2022_uf.csv", row.names = FALSE)

# Urbanização 2010 (SIDRA 202)
u <- jsonlite::fromJSON("dados/brutos/censo2010_urbanizacao.json")[-1, ]
urb <- u |> transmute(mun6 = substr(D1C, 1, 6), sit = D4C, V = num(V)) |>
  group_by(mun6) |> summarise(urbanizacao = 100 * sum(V[sit == "1"]) / sum(V[sit == "0"]))
base <- base |> left_join(urb, by = "mun6")

write.csv(base, "dados/final/ivs_2010_e_proxy_2022_sudeste.csv", row.names = FALSE)
cat("ok:", nrow(base), "municípios\n")
