# Lista Brasileira de Internações por Condições Sensíveis à Atenção Primária
# Portaria SAS/MS nº 221, de 17 de abril de 2008 (19 grupos)
# Cada grupo: vetor de códigos CID-10 em 3 caracteres (categoria) ou 4 caracteres (subcategoria).

expande <- function(letra, de, ate) sprintf("%s%02d", letra, de:ate)

icsap_grupos <- list(
  "01 Preveníveis por imunização e condições sensíveis" = c(
    expande("A", 33, 37), "A95", "B16", "B05", "B06", "B26", "G000", "A170", "A19",
    "A150", "A151", "A152", "A153", "A160", "A161", "A162",
    "A154", "A155", "A156", "A157", "A158", "A159", "A163", "A164", "A165", "A166", "A167", "A168", "A169",
    "A171", "A172", "A173", "A174", "A175", "A176", "A177", "A178", "A179", "A18",
    "I00", "I01", "I02", "A51", "A52", "A53", expande("B", 50, 54), "B77"),
  "02 Gastroenterites infecciosas e complicações" = c("E86", expande("A", 0, 9)),
  "03 Anemia" = "D50",
  "04 Deficiências nutricionais" = c(expande("E", 40, 46), expande("E", 50, 64)),
  "05 Infecções de ouvido, nariz e garganta" = c("H66", "J00", "J01", "J02", "J03", "J06", "J31"),
  "06 Pneumonias bacterianas" = c("J13", "J14", "J153", "J154", "J158", "J159", "J181"),
  "07 Asma" = c("J45", "J46"),
  "08 Doenças pulmonares" = c("J20", "J21", expande("J", 40, 44), "J47"),
  "09 Hipertensão" = c("I10", "I11"),
  "10 Angina" = "I20",
  "11 Insuficiência cardíaca" = c("I50", "J81"),
  "12 Doenças cerebrovasculares" = c(expande("I", 63, 67), "I69", "G45", "G46"),
  "13 Diabetes mellitus" = expande("E", 10, 14),
  "14 Epilepsias" = c("G40", "G41"),
  "15 Infecção no rim e trato urinário" = c("N10", "N11", "N12", "N30", "N34", "N390"),
  "16 Infecção da pele e tecido subcutâneo" = c("A46", "L01", "L02", "L03", "L04", "L08"),
  "17 Doença inflamatória de órgãos pélvicos femininos" = c("N70", "N71", "N72", "N73", "N75", "N76"),
  "18 Úlcera gastrointestinal" = c("K25", "K26", "K27", "K28", "K920", "K921", "K922"),
  "19 Doenças relacionadas ao pré-natal e parto" = c("O23", "A50", "P350")
)

# Classifica um vetor de CID (ex.: "J45", "J459", "N390") no grupo ICSAP; NA se não for ICSAP.
# Prioridade: subcategoria (4 caracteres) antes da categoria (3 caracteres).
classifica_icsap <- function(cid) {
  cid <- toupper(gsub("[^A-Za-z0-9]", "", cid))
  tab <- utils::stack(icsap_grupos)
  tab$ind <- as.character(tab$ind)
  t4 <- tab[nchar(tab$values) == 4, ]
  t3 <- tab[nchar(tab$values) == 3, ]
  g4 <- t4$ind[match(substr(cid, 1, 4), t4$values)]
  g3 <- t3$ind[match(substr(cid, 1, 3), t3$values)]
  ifelse(!is.na(g4), g4, g3)
}
