##
## Diagnostico dos dados brutos da analise de tendencia (SCADA e Curtailments): que ficheiros ha', quais sao lidos e que
## datas cobrem -- e o que a cache em disco tem
##
## Para cada dataset:
##   1. por FICHEIRO: tamanho, data de modificacao, datas no nome, n.o de colunas, linhas, 1.o e ultimo instante lidos do
##      CONTEUDO, dias com dados, e uma bandeira (erro de leitura, vazio, ignorado pelo leitor por ter outro n.o de
##      colunas, fora do periodo da analise, datas do conteudo diferentes das do nome);
##   2. por MES do periodo (trend_ini_date a trend_end_date): linhas e dias com dados nos ficheiros que o leitor
##      carregaria, e na CACHE (cache/<parque>/*.fst) -- "Files have data not in the cache" diz que a cache esta' desatualizada
##      (reler os brutos: force_reread_* <- TRUE em inputs/responseTrendSettings.R);
##   3. grafico: cobertura de cada ficheiro (do 1.o ao ultimo instante), para ver os buracos.
## Le so' a coluna de tempo de cada CSV e as colunas start/end de cada xlsx (rapido, mesmo com o SCADA grande).
##
## Uso: dar Source a este ficheiro (usa o parque e o periodo de inputs/responseTrendSettings.R).
## Saida: consola e outputs/response_trend_data_check_<parque>_<AAAAMMDD_HHMM>.xlsx / .png (em ingles).
##

packages <- c('purrr', 'tidyverse', 'lubridate', 'ggplot2', 'janitor', 'readxl', 'writexl', 'data.table', 'fst', 'rstudioapi')
for (p in packages) {
  if (!require(p, character.only = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}
tryCatch({
  active_doc_path <- rstudioapi::getActiveDocumentContext()$path
  if (isTRUE(nzchar(active_doc_path))) setwd(dirname(active_doc_path))
}, error = function(e) message("Aviso: a usar a working directory atual: ", getwd()))
folder_input <- "inputs"
if (!dir.exists(folder_input) || !dir.exists("R")) stop("Working directory nao esta na raiz do projeto: ", getwd())

source("R/write_utils.R"); source("R/read_utils.R"); source("R/data_cache.R")
source("R/monthly_report_utils.R"); source("R/monthly_data_check.R"); source("R/data_file_coverage.R")

source(file.path(folder_input, "responseTrendSettings.R"))
report_month <- format(as.Date(trend_ini_date), "%Y-%m")          # so' para carregar o settings mensal
source(file.path(folder_input, trend_farm_settings_file))
ini <- as.POSIXct(paste(trend_ini_date, "00:00:00"), tz = proj_timezone)
end <- as.POSIXct(paste(trend_end_date, "23:59:59"), tz = proj_timezone)
databases_dirs <- unique(c(databases_dir, if (exists("databases_dir_alt")) databases_dir_alt))
farm_pattern_arg <- if (exists("farm_pattern")) farm_pattern else NULL
folder_cache <- file.path("cache", farm_code)
months <- format(seq(as.Date(format(as.Date(trend_ini_date), "%Y-%m-01")), as.Date(trend_end_date), by = "month"), "%Y-%m")
run_stamp <- format(Sys.time(), "%Y%m%d_%H%M")
message(sprintf("Parque %s -- periodo %s a %s -- pastas: %s", trend_farm, trend_ini_date, trend_end_date, paste(databases_dirs, collapse = "; ")))

## Os tempos dos ficheiros vem como "relogio" local lido em UTC: compara-se com os limites do periodo na mesma base
ini_cmp <- as.POSIXct(format(ini, "%Y-%m-%d %H:%M:%S"), tz = "UTC"); end_cmp <- as.POSIXct(format(end, "%Y-%m-%d %H:%M:%S"), tz = "UTC")

datasets <- list(
  SCADA = list(pattern = scada_pattern, reader = read_csv_times, time = "datetime", cache = "scada_dt_unfilt.fst", check_ncol = TRUE),
  Curtailments = list(pattern = curtailments_pattern, reader = read_xlsx_times, time = "start", cache = "curtl_dt_unfilt.fst", check_ncol = FALSE)
)

files_out <- list(); month_out <- list(); verdict <- list()
for (ds in names(datasets)) {
  d <- datasets[[ds]]
  files <- list_files_multi_dir(databases_dirs, d$pattern, farm_pattern_arg)
  dup <- files[duplicated(basename(files))]
  if (length(dup) > 0L) message(sprintf("%s: %d ficheiro(s) com o mesmo nome em mais de 1 pasta (o leitor usa o da 1.a pasta).", ds, length(dup)))
  files <- files[!duplicated(basename(files))]
  if (length(files) == 0L) { message(ds, ": NENHUM ficheiro encontrado com o padrao ", d$pattern); next }
  message(sprintf("%s: a ler a coluna de tempo de %d ficheiro(s) ...", ds, length(files)))
  tbl <- flag_file_coverage(file_coverage_table(files, d$reader), ini_cmp, end_cmp, check_ncol = d$check_ncol)
  files_out[[ds]] <- cbind(dataset = ds, data.table::copy(tbl)[, `:=`(first = format(first, "%Y-%m-%d %H:%M"), last = format(last, "%Y-%m-%d %H:%M"))])

  ## por mes: ficheiros que o leitor carregaria vs cache
  tm <- loaded_times(tbl)
  from_files <- if (length(tm)) monthly_dataset_coverage(data.table(t = tm), "t", NULL, months, "UTC") else NULL
  cache_file <- file.path(folder_cache, d$cache)
  from_cache <- if (file.exists(cache_file)) {
    cdt <- load_or_read_cache(cache_file, function() NULL, force_reread = FALSE, tz = proj_timezone)
    if (d$time %in% names(cdt) && nrow(cdt) > 0L) monthly_dataset_coverage(cdt, d$time, NULL, months, proj_timezone) else NULL
  } else NULL
  if (is.null(from_cache)) message(ds, ": cache ausente ou vazia em ", cache_file)
  m <- data.table(dataset = ds, month = months)
  m <- merge(m, if (!is.null(from_files)) from_files[, .(month, files_rows = rows, files_days = days_with_data, files_days_in_month = days_in_month)] else data.table(month = months), by = "month", all.x = TRUE)
  m <- merge(m, if (!is.null(from_cache)) from_cache[, .(month, cache_rows = rows, cache_days = days_with_data)] else data.table(month = months), by = "month", all.x = TRUE)
  for (cc in c("files_rows", "files_days", "cache_rows", "cache_days")) if (!cc %in% names(m)) m[, (cc) := NA_integer_]
  m[, verdict := data.table::fcase(
    is.na(files_rows) | files_rows == 0L, "No data in the files",
    is.na(cache_rows) | cache_rows == 0L, "Files have data not in the cache (cache empty for this month)",
    cache_rows < 0.98 * files_rows, "Files have data not in the cache (cache is out of date)",
    files_days < 0.9 * files_days_in_month, "Gaps in the files (days with data below 90% of the month)",
    default = "OK")]
  month_out[[ds]] <- m[order(month)]
}
files_tbl <- rbindlist(files_out, fill = TRUE); month_tbl <- rbindlist(month_out, fill = TRUE)

cat("\n--- Files (content dates) ---\n"); print(files_tbl[, .(dataset, file, rows, first, last, days_with_data, flag)], nrows = 200)
cat("\n--- By month: files that the reader would load vs cache ---\n"); print(month_tbl)

## Grafico: cobertura de cada ficheiro
if (nrow(files_tbl) > 0L) {
  g <- copy(files_tbl)[!is.na(first)]
  g[, `:=`(first_t = as.POSIXct(first, tz = "UTC"), last_t = as.POSIXct(last, tz = "UTC"))]
  g[, status := fifelse(used_by_reader, "Loaded by the reader", "Not loaded (error, empty or ignored)")]
  g[, file := factor(file, levels = rev(unique(file[order(first_t)])))]
  p <- ggplot(g, aes(y = file, colour = status)) +
    geom_segment(aes(x = first_t, xend = last_t, yend = file), linewidth = 2.5) +
    annotate("rect", xmin = ini_cmp, xmax = end_cmp, ymin = -Inf, ymax = Inf, alpha = 0.08, fill = "#2a78d6") +
    facet_grid(dataset ~ ., scales = "free_y", space = "free_y") +
    scale_colour_manual(values = c("Loaded by the reader" = "#2a78d6", "Not loaded (error, empty or ignored)" = "#d6452a")) +
    labs(x = NULL, y = NULL, colour = NULL, title = sprintf("%s: date coverage of each raw file (shaded: analysis period)", trend_farm)) +
    theme_minimal(base_size = 8) + theme(legend.position = "bottom")
  dir.create("outputs", showWarnings = FALSE)
  ggsave(file.path("outputs", sprintf("response_trend_data_check_%s_%s.png", trend_farm, run_stamp)), p, width = 10, height = 2 + 0.16 * nrow(g), dpi = 200, limitsize = FALSE)
}
write_xlsx_local(list(Files = files_tbl, By_month = month_tbl), file.path("outputs", sprintf("response_trend_data_check_%s_%s.xlsx", trend_farm, run_stamp)))
message("Gravado em outputs/: response_trend_data_check_", trend_farm, "_", run_stamp, ".xlsx / .png")
