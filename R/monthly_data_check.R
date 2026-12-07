##
## Verificacao previa dos dados dos relatorios mensais: o que ha' em cada dataset, por mes
##
## Funcoes puras (testaveis sem dados reais) usadas por check_monthly_data_ready.R.
## Para cada (dataset, mes): n.o de linhas, 1.o e ultimo instante, dias com dados / dias do mes,
## n.o de unidades (unidades IDF nos heartbeats, turbinas no SCADA/curtailments) e uma bandeira em
## ingles (vai para o xlsx): "No data", "Starts after the month start", "Ends before the month end",
## "Gaps (x% of the days)", "Fewer units than other months" ou "OK".
##
## Depende de: data.table, lubridate (month_bounds() de R/monthly_report_utils.R)
##

## Datas (AAAAMMDD) que aparecem nos NOMES dos ficheiros -- cobertura aproximada sem ler os ficheiros.
## Devolve list(n_files, first, last) (Date; NA se nenhum nome tiver data).
file_name_dates <- function(files) {
  nm <- basename(files)
  d <- unlist(regmatches(nm, gregexpr("(?<![0-9])20[0-9]{2}(0[1-9]|1[0-2])(0[1-9]|[12][0-9]|3[01])(?![0-9])", nm, perl = TRUE)))
  d <- suppressWarnings(as.Date(d, "%Y%m%d"))
  d <- d[!is.na(d)]
  list(n_files = length(files), first = if (length(d)) min(d) else as.Date(NA), last = if (length(d)) max(d) else as.Date(NA))
}

## Cobertura de 1 dataset por mes.
##   dt: data.table com a coluna de tempo (time_col, POSIXct) e, opcionalmente, unit_col
##   months: "AAAAMM"-style "YYYY-MM"; tz: fuso do parque
##   min_pct_days: abaixo desta % de dias com dados -> "Gaps"
monthly_dataset_coverage <- function(dt, time_col, unit_col = NULL, months, tz, min_pct_days = 90) {
  dt <- data.table::as.data.table(dt)
  rows <- lapply(months, function(m) {
    b <- month_bounds(m, tz)
    x <- dt[get(time_col) >= b$ini & get(time_col) <= b$end]
    days_in_month <- as.integer(as.Date(b$end, tz = tz) - as.Date(b$ini, tz = tz)) + 1L
    days_with <- if (nrow(x)) data.table::uniqueN(as.Date(x[[time_col]], tz = tz)) else 0L
    data.table::data.table(
      month = m, rows = nrow(x),
      first = if (nrow(x)) min(x[[time_col]]) else as.POSIXct(NA, tz = tz),
      last = if (nrow(x)) max(x[[time_col]]) else as.POSIXct(NA, tz = tz),
      days_with_data = days_with, days_in_month = days_in_month,
      pct_days = round(100 * days_with / days_in_month, 1),
      n_units = if (!is.null(unit_col) && nrow(x)) data.table::uniqueN(x[[unit_col]]) else NA_integer_,
      month_start = b$ini, month_end = b$end)
  })
  out <- data.table::rbindlist(rows)
  max_units <- if (all(is.na(out$n_units))) NA_real_ else max(out$n_units, na.rm = TRUE)
  out[, flag := vapply(seq_len(.N), function(i) {
    if (rows[i] == 0L) return("No data")
    f <- character(0)
    if (first[i] > month_start[i] + 86400) f <- c(f, "Starts after the month start")
    if (last[i] < month_end[i] - 86400) f <- c(f, "Ends before the month end")
    if (pct_days[i] < min_pct_days) f <- c(f, sprintf("Gaps (%.0f%% of the days)", pct_days[i]))
    if (!is.na(max_units) && !is.na(n_units[i]) && n_units[i] < 0.8 * max_units) f <- c(f, "Fewer units than other months")
    if (length(f)) paste(f, collapse = "; ") else "OK"
  }, character(1))]
  out[, c("month_start", "month_end") := NULL]
  out[]
}
