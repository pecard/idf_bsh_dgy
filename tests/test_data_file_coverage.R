## Teste de R/data_file_coverage.R com ficheiros sinteticos (nomes _test; nao toca nos objetos reais do pipeline)
library(data.table); library(lubridate)
source("R/monthly_report_utils.R"); source("R/monthly_data_check.R"); source("R/data_file_coverage.R")
d <- tempfile(); dir.create(d)
mk <- function(nm, dates, extra = FALSE) {
  x <- data.frame(LogTimestamp = paste(dates, "10:00:00"), TurbineLabel = "T1", ReadingName = "RPM", Value = 1)
  if (extra) x$Extra <- 1
  write.csv(x, file.path(d, nm), row.names = FALSE)
}
mk("SCADA_X_20260701_20260731.csv", c("2026-07-01", "2026-07-20", "2026-07-31"))
mk("SCADA_X_20260801_20260831.csv", c("2026-08-01", "2026-08-31"))
mk("SCADA_X_20260901_20260930.csv", c("2026-09-01", "2026-09-30"), extra = TRUE)   # n.o de colunas diferente -> ignorado
mk("SCADA_X_20261001_20261031.csv", c("2026-08-05", "2026-08-06"))                  # conteudo != nome
files <- sort(list.files(d, full.names = TRUE))
tbl_test <- flag_file_coverage(file_coverage_table(files, read_csv_times),
                               as.POSIXct("2026-07-01", tz = "UTC"), as.POSIXct("2026-11-30 23:59:59", tz = "UTC"))
stopifnot(nrow(tbl_test) == 4L,
          tbl_test[file == "SCADA_X_20260701_20260731.csv", flag] == "OK",
          grepl("^Ignored", tbl_test[file == "SCADA_X_20260901_20260930.csv", flag]),
          grepl("differ from the file name", tbl_test[file == "SCADA_X_20261001_20261031.csv", flag]),
          identical(tbl_test$used_by_reader, c(TRUE, TRUE, FALSE, TRUE)))
lt_test <- loaded_times(tbl_test)
stopifnot(length(lt_test) == 3L + 2L + 2L, !any(format(lt_test, "%m") == "09"))
cov_test <- monthly_dataset_coverage(data.table(t = lt_test), "t", NULL, c("2026-07", "2026-09"), "UTC")
stopifnot(cov_test[month == "2026-07", rows] == 3L, cov_test[month == "2026-09", rows] == 0L)
## erro de leitura (ficheiro nao e' xlsx) fica registado em vez de abortar
bad <- file.path(d, "Curtailments_X_20260701.xlsx"); writeLines("nao e' xlsx", bad)
if (requireNamespace("readxl", quietly = TRUE)) {
  tb_test <- flag_file_coverage(file_coverage_table(bad, read_xlsx_times), as.POSIXct("2026-07-01", tz = "UTC"), as.POSIXct("2026-11-30", tz = "UTC"), check_ncol = FALSE)
  stopifnot(grepl("^Read error", tb_test$flag), !tb_test$used_by_reader)
}
cat("test_data_file_coverage OK\n")
