## Regressao: os leitores usados por run_response_trend.R (curtailments, SCADA) funcionam com os pacotes que o
## PROPRIO script anexa (a lista `packages` de run_response_trend.R) -- erro real de 2026-12: a releitura dos
## curtailments falhava com 'could not find function "mutate"' porque dplyr/magrittr nao estavam na lista.
## Nao carrega nenhum pacote alem dos do script; pacotes em falta na maquina de teste (ex: fst) sao ignorados.
exprs <- parse("run_response_trend.R")
pk_expr <- Filter(function(e) is.call(e) && identical(e[[1L]], as.name("<-")) && identical(e[[2L]], as.name("packages")), exprs)
stopifnot(length(pk_expr) == 1L)
packages <- eval(pk_expr[[1L]][[3L]])
stopifnot(all(c("tidyverse", "data.table", "janitor") %in% packages), which(packages == "tidyverse") < which(packages == "data.table"))
for (p in packages) if (requireNamespace(p, quietly = TRUE)) suppressMessages(suppressWarnings(library(p, character.only = TRUE)))

source("R/read_utils.R"); source("R/read_curtailments.R"); source("R/read_scada.R")
d <- tempfile(); dir.create(d)
tz <- "Asia/Samarkand"

## curtailments: .xlsx com 1 linha de titulo antes do cabecalho (skip = 1)
m <- rbind(c("Curtailment orders", "", "", "", ""),
           c("start", "end", "turbine", "track_id", "species"),
           c("2026-07-01 10:00:00", "2026-07-01 10:02:00", "DZH01", "t1", "Egyptian-Vulture"),
           c("2026-07-02 11:00:00", "2026-07-02 11:01:30", "DZH02", "t2", "Steppe-Eagle"))
writexl::write_xlsx(as.data.frame(m), file.path(d, "DGY_curtail_orders_20260701.xlsx"), col_names = FALSE)
cu <- read_curtailments_data(d, "^(DGY.*curtail_orders)", tz = tz, farm_pattern = "DGY")
stopifnot(data.table::is.data.table(cu), nrow(cu) == 2L, inherits(cu$start, "POSIXct"), identical(attr(cu$start, "tzone"), tz), identical(cu$turbine, c("DZH01", "DZH02")), "monthy_y" %in% names(cu))

## SCADA: csv com a coluna logtimestamp
sc <- data.frame(LogTimestamp = c("2026-07-01 10:00:00", "2026-07-01 10:00:10"), TurbineLabel = "DZH01", ReadingName = "RPM", Value = c(12, 11))
write.csv(sc, file.path(d, "SCADA_DGY_20260701.csv"), row.names = FALSE)
sd <- read_scada_data(d, "(SCADA_.*DGY.*csv)", tz = tz, farm_pattern = "DGY")
stopifnot(nrow(sd) == 2L, inherits(sd$datetime, "POSIXct"), "turbinelabel" %in% names(sd))
## o leitor de curtailments e' auto-contido: funciona num processo R limpo, SEM dplyr/tidyverse anexados
chk <- tempfile(fileext = ".R")
writeLines(c('suppressMessages(library(data.table))', 'source("R/read_utils.R"); source("R/read_curtailments.R")',
             sprintf('cu <- read_curtailments_data("%s", "^(DGY.*curtail_orders)", tz = "%s", farm_pattern = "DGY")', gsub("\\\\", "/", d), tz),
             'stopifnot(!"package:dplyr" %in% search(), is.data.table(cu), nrow(cu) == 2L)',
             'stopifnot(is.null(read_curtailments_data(tempdir(), "^nao_existe_", tz = "UTC")))'), chk)
stopifnot(system2(file.path(R.home("bin"), "Rscript"), chk, stdout = FALSE, stderr = FALSE) == 0L)
cat("test_response_trend_readers OK\n")
