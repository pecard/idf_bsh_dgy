##
## Verificacao previa dos dados dos relatorios mensais (BSH, DGY) -- correr ANTES do lote
##
## Para cada parque e mes, mostra o que ha' em cada um dos 4 datasets (tracks, curtailments,
## heartbeats, SCADA): n.o de linhas, 1.o e ultimo instante, dias com dados, n.o de unidades/turbinas,
## e bandeiras ("No data", "Ends before the month end", "Gaps (x% of the days)", ...), e diz se
## a cache em disco esta' desatualizada face aos ficheiros brutos (ficheiros mais recentes que a
## cache -> usar reread_raw_first_month <- TRUE em run_monthly_reports_batch.R).
##
## Le so' a CACHE em disco (cache/<parque>/*.fst) e os NOMES/datas dos ficheiros brutos; nao le
## os ficheiros brutos (rapido). Se a cache de um dataset nao existir, avisa: a 1.a corrida do lote
## vai le-lo dos brutos.
##
## Uso: editar check_months/check_farms (iguais aos de run_monthly_reports_batch.R) e dar Source.
## Saida: tabelas na consola e outputs/monthly/data_ready_check_<AAAAMMDD_HHMM>.xlsx (em ingles).
##

packages <- c('data.table', 'lubridate', 'fst', 'writexl', 'rstudioapi')
for (p in packages) {
  if (!require(p, character.only = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}
tryCatch({
  active_doc_path <- rstudioapi::getActiveDocumentContext()$path
  if (isTRUE(nzchar(active_doc_path))) setwd(dirname(active_doc_path))
}, error = function(e) message("Aviso: a usar a working directory atual: ", getwd()))
if (!dir.exists("inputs") || !dir.exists("R")) stop("Working directory nao esta na raiz do projeto: ", getwd())

source("R/read_utils.R")          # list_files_multi_dir()
source("R/data_cache.R")          # load_or_read_cache()
source("R/write_utils.R")         # write_xlsx_local()
source("R/monthly_report_utils.R")  # month_bounds()
source("R/monthly_data_check.R")

check_months <- c("2026-08", "2026-09", "2026-10", "2026-11")
check_farms <- c(BSH = "monthlyReportSettings_BSH.R", DGY = "monthlyReportSettings_DGY.R")

## dataset -> (pattern no settings, coluna de tempo, coluna de unidade, nome do ficheiro de cache)
datasets <- list(
  Tracks       = list(pattern = "trackreport_pattern",  time = "timestamp", unit = "idf",         cache = "track_dt_unfilt.fst"),
  Curtailments = list(pattern = "curtailments_pattern", time = "start",     unit = "turbine",     cache = "curtl_dt_unfilt.fst"),
  Heartbeats   = list(pattern = "heartbeats_pattern",   time = "timestamp", unit = "idf",         cache = "heartb_dt_unfilt.fst"),
  SCADA        = list(pattern = "scada_pattern",        time = "datetime",  unit = "turbinelabel", cache = "scada_dt_unfilt.fst")
)

files_rows <- list(); cache_rows <- list(); cov_rows <- list()

for (farm_key in names(check_farms)) {
  ## settings do parque num ambiente a parte (nao sobrescreve nada na sessao)
  env <- new.env()
  env$report_month <- check_months[1L]; env$folder_input <- "inputs"
  sys.source(file.path("inputs", check_farms[[farm_key]]), envir = env)
  tz <- env$proj_timezone
  farm_code <- if (!is.null(env$farm_code)) env$farm_code else farm_key
  dirs <- unique(c(env$databases_dir, if (exists("databases_dir_alt", envir = env)) env$databases_dir_alt))
  farm_pattern <- if (exists("farm_pattern", envir = env)) env$farm_pattern else NULL
  message(sprintf("\n===== %s (%s) =====", farm_key, paste(dirs, collapse = "; ")))

  for (ds in names(datasets)) {
    d <- datasets[[ds]]

    ## ficheiros brutos: n.o, datas nos nomes, ficheiro mais recente
    files <- tryCatch(list_files_multi_dir(dirs, get(d$pattern, envir = env), farm_pattern), error = function(e) character(0))
    fd <- file_name_dates(files)
    newest <- if (length(files)) max(file.mtime(files)) else as.POSIXct(NA)
    files_rows[[length(files_rows) + 1L]] <- data.table(
      farm = farm_key, dataset = ds, files = fd$n_files, first_date_in_names = fd$first, last_date_in_names = fd$last,
      newest_file_modified = newest)

    ## cache em disco
    cache_file <- file.path("cache", farm_code, d$cache)
    if (!file.exists(cache_file)) {
      cache_rows[[length(cache_rows) + 1L]] <- data.table(farm = farm_key, dataset = ds, cache = "Missing", rows = NA_integer_,
        cache_modified = as.POSIXct(NA), note = "No cache: the first batch run reads this dataset from the raw files.")
      next
    }
    dt <- load_or_read_cache(cache_file, function() NULL, force_reread = FALSE, tz = tz)
    stale <- length(files) > 0L && !is.na(newest) && newest > file.mtime(cache_file)
    cache_rows[[length(cache_rows) + 1L]] <- data.table(farm = farm_key, dataset = ds, cache = if (nrow(dt) == 0L) "Empty" else "OK", rows = nrow(dt),
      cache_modified = file.mtime(cache_file),
      note = if (stale) "Raw files are newer than the cache: use reread_raw_first_month <- TRUE." else "")
    if (nrow(dt) == 0L || !d$time %in% names(dt)) next

    cov <- monthly_dataset_coverage(dt, d$time, if (d$unit %in% names(dt)) d$unit else NULL, check_months, tz)
    cov_rows[[length(cov_rows) + 1L]] <- cbind(farm = farm_key, dataset = ds, cov)
  }
}

files_tbl <- rbindlist(files_rows); cache_tbl <- rbindlist(cache_rows); coverage_tbl <- rbindlist(cov_rows)

## Veredicto por parque e mes: "Ready" se nenhum dataset tiver bandeira (as curtailments podem ter
## dias sem ordens, por isso so' contam "No data" e "Ends before the month end")
coverage_tbl[, relevant := fifelse(dataset == "Curtailments",
                                   grepl("No data|Ends before the month end", flag), flag != "OK")]
verdict <- coverage_tbl[, .(
  verdict = if (any(relevant)) paste0("Check: ", paste(unique(dataset[relevant]), collapse = ", ")) else "Ready"
), by = .(farm, month)]
missing_ds <- cache_tbl[cache != "OK", .(farm, dataset)]
if (nrow(missing_ds) > 0L) message("Datasets sem cache utilizavel: ", paste(missing_ds$farm, missing_ds$dataset, sep = "/", collapse = ", "))

cat("\n--- Raw files (counts, dates in the file names) ---\n"); print(files_tbl)
cat("\n--- Cache ---\n"); print(cache_tbl)
cat("\n--- Coverage by month ---\n"); print(coverage_tbl[, .(farm, dataset, month, rows, first = format(first, "%m-%d %H:%M"), last = format(last, "%m-%d %H:%M"),
                                                             days = sprintf("%d/%d", days_with_data, days_in_month), n_units, flag)])
cat("\n--- Verdict ---\n"); print(verdict)

dir.create(file.path("outputs", "monthly"), showWarnings = FALSE, recursive = TRUE)
out_x <- file.path("outputs", "monthly", sprintf("data_ready_check_%s.xlsx", format(Sys.time(), "%Y%m%d_%H%M")))
coverage_out <- copy(coverage_tbl)[, relevant := NULL]
write_xlsx_local(list(Verdict = verdict, Coverage_by_month = coverage_out, Cache = cache_tbl, Raw_files = files_tbl), out_x)
message("Gravado: ", out_x)
