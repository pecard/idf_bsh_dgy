##
## Cobertura de datas FICHEIRO A FICHEIRO dos dados brutos (SCADA .csv, Curtailments .xlsx)
##
## Para perceber que ficheiros estao na pasta de dados, quais sao realmente lidos pelos leitores do projeto e que
## datas cada um cobre -- e comparar com o que esta na cache em disco. Le so' a coluna de tempo de cada CSV (rapido)
## e as colunas start/end de cada xlsx. Funcoes puras, testaveis sem dados reais (tests/test_data_file_coverage.R);
## usadas por check_response_trend_data.R.
##
## Depende de: data.table, readxl, R/monthly_data_check.R (file_name_dates(), monthly_dataset_coverage()) e
## R/monthly_report_utils.R (month_bounds()) so' nas funcoes de resumo mensal.
##

## Tempos (POSIXct, "relogio" local lido como UTC) de uma coluna de um CSV, mais o n.o de colunas do ficheiro
read_csv_times <- function(f, time_col = "logtimestamp") {
  out <- list(ncol = NA_integer_, times = as.POSIXct(character(), tz = "UTC"), error = NA_character_)
  tryCatch({
    hdr <- names(data.table::fread(f, nrows = 0L))
    out$ncol <- length(hdr)
    idx <- which(tolower(hdr) == tolower(time_col))
    if (length(idx) == 0L) { out$error <- sprintf("time column '%s' not found", time_col); return(out) }
    x <- data.table::fread(f, select = idx[1L], na.strings = "NULL")[[1L]]
    if (!inherits(x, "POSIXct")) x <- as.POSIXct(as.character(x), tz = "UTC", tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d"))
    out$times <- x
    out
  }, error = function(e) { out$error <<- conditionMessage(e); out })
}

## Tempos de inicio das ordens (coluna start) de um xlsx de curtailments (1 linha de titulo antes do cabecalho)
read_xlsx_times <- function(f, time_col = "start") {
  out <- list(ncol = NA_integer_, times = as.POSIXct(character(), tz = "UTC"), error = NA_character_, turbines = character())
  tryCatch({
    x <- readxl::read_xlsx(f, sheet = 1, skip = 1)
    nm <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(names(x))))
    out$ncol <- ncol(x)
    if (!time_col %in% nm) { out$error <- sprintf("column '%s' not found", time_col); return(out) }
    v <- x[[which(nm == time_col)[1L]]]
    if (!inherits(v, "POSIXct")) v <- as.POSIXct(as.character(v), tz = "UTC")
    out$times <- v
    if ("turbine" %in% nm) out$turbines <- as.character(x[[which(nm == "turbine")[1L]]])
    out
  }, error = function(e) { out$error <<- conditionMessage(e); out })
}

## 1 linha por ficheiro: tamanho, modificacao, n.o de colunas, linhas, 1.o/ultimo instante, dias com dados.
## `reader` e' read_csv_times ou read_xlsx_times; devolve tambem a lista de tempos por ficheiro (attr "times").
file_coverage_table <- function(files, reader, ...) {
  rd <- lapply(files, function(f) reader(f, ...))
  tbl <- data.table::data.table(
    file = basename(files), size_mb = round(file.size(files) / 1e6, 2), modified = as.POSIXct(file.mtime(files)),
    ncol = vapply(rd, function(r) r$ncol, integer(1)),
    rows = vapply(rd, function(r) length(r$times), integer(1)),
    first = do.call(c, lapply(rd, function(r) if (length(r$times)) min(r$times, na.rm = TRUE) else as.POSIXct(NA, tz = "UTC"))),
    last = do.call(c, lapply(rd, function(r) if (length(r$times)) max(r$times, na.rm = TRUE) else as.POSIXct(NA, tz = "UTC"))),
    days_with_data = vapply(rd, function(r) if (length(r$times)) length(unique(as.Date(r$times))) else 0L, integer(1)),
    read_error = vapply(rd, function(r) r$error, character(1))
  )
  data.table::setattr(tbl, "times", stats::setNames(lapply(rd, function(r) r$times), basename(files)))
  tb <- stats::setNames(lapply(rd, function(r) r$turbines), basename(files))
  data.table::setattr(tbl, "turbines", tb)
  tbl[, turbines_top := vapply(tb, function(v) if (length(v)) paste(utils::head(names(sort(table(v), decreasing = TRUE)), 4L), collapse = ", ") else NA_character_, character(1))]
  tbl[]
}

## Bandeiras (em ingles, vao para o xlsx) por ficheiro:
##   "Read error: ..."; "Empty"; "Ignored by the reader (n columns)" (so' CSV: o n.o de colunas difere da maioria,
##   mesma regra de read_csv_files_safe()); "Outside the analysis period"; "Content dates differ from the file name dates"
##   (o conteudo comeca/acaba a mais de tol_days dos extremos das datas do nome); "OK".
flag_file_coverage <- function(tbl, period_ini, period_end, check_ncol = TRUE, tol_days = 2, known_turbines = NULL) {
  t <- data.table::copy(tbl)
  tb <- attr(tbl, "turbines")
  expected <- if (check_ncol && any(!is.na(t$ncol))) as.integer(names(sort(table(t$ncol[!is.na(t$ncol)]), decreasing = TRUE))[1L]) else NA_integer_
  nd <- lapply(t$file, function(f) file_name_dates(f))
  t[, flag := vapply(seq_len(.N), function(i) {
    if (!is.na(read_error[i])) return(paste0("Read error: ", read_error[i]))
    if (rows[i] == 0L) return("Empty")
    f <- character(0)
    if (check_ncol && !is.na(expected) && !is.na(ncol[i]) && ncol[i] != expected) f <- c(f, sprintf("Ignored by the reader (%d columns, majority has %d)", ncol[i], expected))
    if (last[i] < period_ini || first[i] > period_end) f <- c(f, "Outside the analysis period")
    n1 <- nd[[i]]$first; n2 <- nd[[i]]$last
    if (!is.na(n1) && (abs(as.numeric(as.Date(first[i]) - n1)) > tol_days || abs(as.numeric(as.Date(last[i]) - n2)) > tol_days)) f <- c(f, "Content dates differ from the file name dates")
    if (!is.null(known_turbines) && !is.null(tb) && length(tb[[file[i]]])) {
      v <- tb[[file[i]]]; share <- mean(v %in% known_turbines)
      if (share == 0) f <- c(f, "No turbine of this file exists in the SCADA (wrong farm?)")
      else if (share < 0.9) f <- c(f, sprintf("Only %d%% of the orders are for turbines present in the SCADA (other farm mixed in?)", round(100 * share)))
    }
    if (length(f)) paste(f, collapse = "; ") else "OK"
  }, character(1))]
  t[, used_by_reader := !grepl("^Read error|^Empty|^Ignored", flag)]
  attr(t, "times") <- attr(tbl, "times"); attr(t, "turbines") <- tb
  t[]
}

## Instantes dos ficheiros que o leitor REALMENTE carregaria (exclui erros, vazios e ignorados), num so' vetor
loaded_times <- function(tbl) {
  tm <- attr(tbl, "times")
  ok <- tbl$used_by_reader
  if (!any(ok)) return(as.POSIXct(character(), tz = "UTC"))
  do.call(c, unname(tm[tbl$file[ok]]))
}


## ---- Cobertura por TURBINA e MES (SCADA) e taxa de "join" das ordens de curtailment ----

## Por turbina x mes: linhas, linhas RPM, dias com dados, % de dias e intervalo mediano entre leituras RPM (s).
## scada_dt: data.table com turbinelabel, datetime (POSIXct), readingname, value. turbines: todas as turbinas a mostrar
## (as sem nenhum dado ficam com 0 linhas em vez de ausentes).
scada_turbine_month_coverage <- function(scada_dt, turbines, months, tz) {
  s <- data.table::as.data.table(scada_dt)
  grid <- data.table::CJ(turbine = turbines, month = months, sorted = FALSE)
  res <- lapply(seq_len(nrow(grid)), function(i) {
    b <- month_bounds(grid$month[i], tz)
    x <- s[turbinelabel == grid$turbine[i] & datetime >= b$ini & datetime <= b$end]
    r <- x[readingname == "RPM"]
    dim <- as.integer(as.Date(b$end, tz = tz) - as.Date(b$ini, tz = tz)) + 1L
    dw <- if (nrow(x)) data.table::uniqueN(as.Date(x$datetime, tz = tz)) else 0L
    gap <- if (nrow(r) > 1L) stats::median(as.numeric(diff(sort(r$datetime)), units = "secs")) else NA_real_
    data.table::data.table(turbine = grid$turbine[i], month = grid$month[i], rows = nrow(x), rpm_rows = nrow(r),
                           days_with_data = dw, days_in_month = dim, pct_days = round(100 * dw / dim, 1), median_rpm_gap_sec = gap)
  })
  data.table::rbindlist(res)
}

## Por turbina x mes: ordens, ordens com leitura RPM fiavel no start ("join" com o SCADA), abaixo do cut-in,
## com latencia calculada. latency_dt: saida de time_to_first_decline().
## Turbinas das ordens que nao existem no SCADA aparecem com n_matched = 0 (ver unmatched_turbine_names()).
curtailment_join_by_turbine_month <- function(latency_dt, tz) {
  x <- data.table::as.data.table(latency_dt)
  if (nrow(x) == 0L) return(data.table::data.table(turbine = character(), month = character(), orders = integer(), matched_start_rpm = integer(),
                                                   pct_matched = numeric(), below_cutin = integer(), with_latency = integer()))
  x[, month := format(start, "%Y-%m", tz = tz)]
  x[, .(orders = .N, matched_start_rpm = sum(!no_data), pct_matched = round(100 * mean(!no_data), 1),
        below_cutin = sum(below_cutin %in% TRUE), with_latency = sum(!is.na(latency_sec))), by = .(turbine, month)][order(turbine, month)]
}

## Nomes de turbina nas ordens que nao existem no SCADA (impede qualquer join)
unmatched_turbine_names <- function(curtl_turbines, scada_turbines) setdiff(unique(curtl_turbines), unique(scada_turbines))

## Mapa de calor turbina x mes (fill = pct); label = texto em cada celula
plot_turbine_month_heatmap <- function(tbl, value_col, label_col, title, fill_lab) {
  ggplot2::ggplot(tbl, ggplot2::aes(x = month, y = turbine, fill = .data[[value_col]])) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = .data[[label_col]]), size = 2.6) +
    ggplot2::scale_fill_gradient(low = "#f4c7bd", high = "#9fd3a7", limits = c(0, 100), na.value = "grey85") +
    ggplot2::labs(x = NULL, y = NULL, fill = fill_lab, title = title) +
    ggplot2::theme_minimal(base_size = 9)
}
