# Extração do SIH/SUS (RD) — MG, ES, RJ, SP; competências jan/2015 até a última disponível
# Guarda só as variáveis necessárias, um parquet por arquivo (retoma de onde parou)
suppressPackageStartupMessages({library(read.dbc); library(arrow)})
options(timeout = 600)
dir_out <- "dados/brutos/sih"; dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)
ftp <- "ftp://ftp.datasus.gov.br/dissemin/publicos/SIHSUS/200801_/Dados/"
lista <- strsplit(rawToChar(curl::curl_fetch_memory(ftp, handle = curl::new_handle(dirlistonly = TRUE))$content), "\r?\n")[[1]]
ufs <- c("ES","RJ","MG","SP")
alvo <- grep(sprintf("^RD(%s)(1[5-9]|2[0-9])(0[1-9]|1[0-2])[.]dbc$", paste(ufs, collapse="|")), lista, value = TRUE)
alvo <- sort(alvo)
cat(length(alvo), "arquivos\n")
vars <- c("IDENT","MUNIC_RES","MUNIC_MOV","DT_INTER","SEXO","IDADE","COD_IDADE","DIAG_PRINC","ANO_CMPT","MES_CMPT","N_AIH")
for (f in alvo) {
  out <- file.path(dir_out, sub("[.]dbc$", ".parquet", f))
  if (file.exists(out)) next
  tmp <- tempfile(fileext = ".dbc")
  ok <- FALSE
  for (k in 1:4) {
    r <- try(download.file(paste0(ftp, f), tmp, mode = "wb", quiet = TRUE), silent = TRUE)
    if (!inherits(r, "try-error") && file.size(tmp) > 0) { ok <- TRUE; break }
    Sys.sleep(5 * k)
  }
  if (!ok) { cat("FALHA download", f, "\n"); next }
  d <- try(read.dbc(tmp, as.is = TRUE), silent = TRUE)
  if (inherits(d, "try-error")) { cat("FALHA leitura", f, "\n"); unlink(tmp); next }
  d <- d[, intersect(vars, names(d))]
  write_parquet(d, out)
  unlink(tmp)
  cat(format(Sys.time(), "%H:%M:%S"), f, nrow(d), "\n")
}
cat("FIM\n")
