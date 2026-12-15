##
## Relatorios mensais em LOTE -- varios meses e parques seguidos (BSH, DGY)
##
## Corre IDF_monthly_report.R uma vez por (parque, mes), na MESMA sessao R, com tudo o que e'
## preciso para as corridas nao interferirem umas nas outras:
##   - limpa a sessao entre corridas (so' ficam os 4 datasets em cache, que sao reutilizados nos
##     meses seguintes do mesmo parque -- nao dependem do mes); objetos do mes anterior (ex:
##     heartb_dt, track_dt, report_params) nunca ficam a mascarar uma falha no mes seguinte;
##   - ao mudar de parque, os datasets em memoria sao descartados (guarda em IDF_monthly_report.R);
##   - releitura dos ficheiros brutos so' no 1.o mes de cada parque (reread_raw_first_month),
##     os outros meses usam a memoria;
##   - o nome da equipa e' definido uma vez (monthly_username) -- sem 1 dialogo por corrida;
##   - backup_previous: se a pasta outputs/monthly/<parque>/<mes>/ ja existir (relatorio ja
##     emitido), copia-a para outputs/monthly/<parque>/_previous/<mes>_<AAAAMMDD_HHMM>/ ANTES de
##     a sobrescrever -- um relatorio emitido nao se perde;
##   - um erro numa corrida nao interrompe as seguintes; no fim fica um resumo e um csv
##     (outputs/monthly/batch_summary_<AAAAMMDD_HHMM>.csv).
##
## Uso: editar as 3 secoes "ESCOLHAS" abaixo e dar Source (source("run_monthly_reports_batch.R")).
## NAO dar source a IDF_monthly_report.R a partir de dentro dele proprio (ver nota nesse ficheiro):
## este e' um lancador separado.
##
## Pre-requisitos: os 4 datasets de cada parque descarregados para databases_dir (ver
## monthlyReportSettings_<PARQUE>.R) e cobrindo os meses pedidos -- check_monthly_data_ready.R
## mostra, por parque e mes, o que ha' em cada dataset antes de correr o lote.
##

##
## ESCOLHAS ----
##

batch_months <- c("2026-08", "2026-09", "2026-10", "2026-11")

batch_farms <- c(                       # nome curto = chave; valor = settings file do parque
  BSH = "monthlyReportSettings_BSH.R",
  DGY = "monthlyReportSettings_DGY.R"
)

monthly_username     <- "Paulo E. Cardoso; Sandra Rodrigues"  # equipa que assina os relatorios
reread_raw_first_month <- TRUE   # TRUE: no 1.o mes de cada parque le os ficheiros brutos e regrava a cache
                                 # (usar depois de descarregar dados novos); FALSE: usa a cache em disco
backup_previous      <- TRUE     # copiar a pasta de um relatorio ja existente antes de o sobrescrever
generate_report      <- TRUE     # FALSE = so' tabelas/xlsx, sem o .docx

monthly_script <- "IDF_monthly_report.R"             # (parametros so' para testes)
output_root    <- file.path("outputs", "monthly")


##
## EXECUCAO ----
##

if (!file.exists(monthly_script) || !dir.exists("inputs")) {
  stop("Working directory nao esta na raiz do projeto (esperava '", monthly_script, "' e 'inputs' em ", getwd(), ").")
}

batch_stamp <- format(Sys.time(), "%Y%m%d_%H%M")
batch_log <- list()

## farm_code de um settings file, sem o executar (precisa so' do nome da pasta de output)
farm_code_of <- function(settings_file, fallback) {
  txt <- readLines(file.path("inputs", settings_file), warn = FALSE)
  hit <- grep("^\\s*farm_code\\s*<-\\s*[\"']", txt, value = TRUE)
  if (length(hit) == 0L) return(fallback)
  sub(".*farm_code\\s*<-\\s*[\"']([^\"']+)[\"'].*", "\\1", hit[1L])
}

## Objetos que sobrevivem entre corridas: as opcoes do lote e os 4 datasets em cache
batch_keep <- c("batch_months", "batch_farms", "monthly_username", "reread_raw_first_month", "backup_previous",
                "generate_report", "monthly_script", "output_root", "batch_stamp", "batch_log", "farm_code_of", "batch_keep",
                "batch_run_one", "batch_main", "track_dt_unfilt", "curtl_dt_unfilt", "scada_dt_unfilt", "heartb_dt_unfilt", ".monthly_cache_farm")

## Uma corrida (parque, mes). Variaveis LOCAIS desta funcao nao sao afetadas pela limpeza da sessao
## global nem pelo que IDF_monthly_report.R definir la'. Devolve 1 linha do registo do lote.
batch_run_one <- function(farm_key, settings_file, farm_dir, month_i, first_month) {
  message(sprintf("\n########## %s -- %s (%s) ##########", farm_key, month_i, format(Sys.time(), "%H:%M:%S")))

  ## Backup de um relatorio ja existente deste parque/mes
  out_folder <- file.path(output_root, farm_dir, month_i)
  if (isTRUE(backup_previous) && dir.exists(out_folder) && length(list.files(out_folder, recursive = TRUE)) > 0L) {
    dest <- file.path(output_root, farm_dir, "_previous", sprintf("%s_%s", month_i, batch_stamp))
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    file.copy(list.files(out_folder, full.names = TRUE), dest, recursive = TRUE)
    message(sprintf("Backup do relatorio existente: %s", dest))
  }

  ## Sessao limpa para esta corrida (mantem so' as opcoes do lote e os datasets em cache) e
  ## variaveis que IDF_monthly_report.R le do ambiente global
  g <- globalenv()
  rm(list = setdiff(ls(envir = g, all.names = TRUE), batch_keep), envir = g)
  assign("report_month", month_i, envir = g)
  assign("monthly_settings_file", settings_file, envir = g)
  assign("force_reread_cache_monthly", isTRUE(reread_raw_first_month) && first_month, envir = g)

  t0 <- Sys.time()
  err <- tryCatch({
    source(monthly_script, echo = FALSE)       # local = FALSE: corre no ambiente global, como sempre
    NA_character_
  }, error = function(e) conditionMessage(e))

  docx <- file.path(out_folder, sprintf("%s_WPP_IDF_monthly_report_%s.docx", farm_dir, month_i))
  data.frame(
    farm = farm_key, month = month_i, minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
    status = if (!is.na(err)) "ERROR" else if (!isTRUE(generate_report)) "OK (no docx requested)" else if (file.exists(docx)) "OK" else "No docx produced",
    docx = if (file.exists(docx)) docx else NA_character_, error = err, stringsAsFactors = FALSE)
}

## Os ciclos correm dentro de uma funcao: as suas variaveis (farm_key, settings_file, i, ...) sao
## locais e nao sao apagadas pela limpeza da sessao global
batch_main <- function() {
  for (farm_key in names(batch_farms)) {
    settings_file <- batch_farms[[farm_key]]
    farm_dir <- farm_code_of(settings_file, farm_key)
    for (i in seq_along(batch_months)) {
      res <- batch_run_one(farm_key, settings_file, farm_dir, batch_months[i], first_month = (i == 1L))
      if (!is.na(res$error)) message(sprintf("ERRO em %s %s: %s", res$farm, res$month, res$error))
      batch_log[[length(batch_log) + 1L]] <<- res
    }
  }
}
batch_main()

batch_summary <- do.call(rbind, batch_log)
dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
summary_file <- file.path(output_root, sprintf("batch_summary_%s.csv", batch_stamp))
write.csv(batch_summary, summary_file, row.names = FALSE)
message("\n===== Resumo do lote =====")
print(batch_summary[, c("farm", "month", "minutes", "status")], row.names = FALSE)
message("Resumo gravado em: ", summary_file)
