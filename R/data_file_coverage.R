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
  out <- list(ncol = NA_integer_, times = as.POSIXct(character(), tz = "UTC"), error = NA_character_)
  tryCatch({
    x <- readxl::read_xlsx(f, sheet = 1, skip = 1)
    nm <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(names(x))))
    out$ncol <- ncol(x)
    if (!time_col %in% nm) { out$error <- sprintf("column '%s' not found", time_col); return(out) }
    v <- x[[which(nm == time_col)[1L]]]
    if (!inherits(v, "POSIXct")) v <- as.POSIXct(as.character(v), tz = "UTC")
    out$times <- v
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
  attr(tbl, "times") <- stats::setNames(lapply(rd, function(r) r$times), basename(files))
  tbl[]
}

## Bandeiras (em ingles, vao para o xlsx) por ficheiro:
##   "Read error: ..."; "Empty"; "Ignored by the reader (n columns)" (so' CSV: o n.o de colunas difere da maioria,
##   mesma regra de read_csv_files_safe()); "Outside the analysis period"; "Content dates differ from the file name dates"
##   (o conteudo comeca/acaba a mais de tol_days dos extremos das datas do nome); "OK".
flag_file_coverage <- function(tbl, period_ini, period_end, check_ncol = TRUE, tol_days = 2) {
  t <- data.table::copy(tbl)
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
    if (length(f)) paste(f, collapse = "; ") else "OK"
  }, character(1))]
  t[, used_by_reader := !grepl("^Read error|^Empty|^Ignored", flag)]
  t[]
}

## Instantes dos ficheiros que o leitor REALMENTE carregaria (exclui erros, vazios e ignorados), num so' vetor
loaded_times <- function(tbl) {
  tm <- attr(tbl, "times")
  ok <- tbl$used_by_reader
  if (!any(ok)) return(as.POSIXct(character(), tz = "UTC"))
  do.call(c, unname(tm[tbl$file[ok]]))
}
