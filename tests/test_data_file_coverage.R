## Teste de R/data_file_coverage.R com ficheiros sinteticos (nomes _test; nao toca nos objetos reais do pipeline)
library(data.table); library(lubridate); library(ggplot2)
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

## cobertura por turbina x mes e join das ordens (dados sinteticos)
source("R/curtailment_response.R"); source("R/curtailment_response_latency.R")
tz <- "UTC"
tms <- seq(as.POSIXct("2026-08-01 00:00:00", tz = tz), as.POSIXct("2026-08-02 23:59:50", tz = tz), by = 10)
scada_dt_test <- rbind(
  data.table(turbinelabel = "A", datetime = tms, readingname = "RPM", value = 12),
  data.table(turbinelabel = "B", datetime = tms[tms < as.POSIXct("2026-08-02", tz = tz)], readingname = "RPM", value = 12))
ctm <- scada_turbine_month_coverage(scada_dt_test, c("A", "B", "C"), c("2026-08", "2026-09"), tz)
stopifnot(ctm[turbine == "A" & month == "2026-08", days_with_data] == 2L, ctm[turbine == "B" & month == "2026-08", days_with_data] == 1L,
          ctm[turbine == "C", sum(rows)] == 0L, ctm[turbine == "A" & month == "2026-08", median_rpm_gap_sec] == 10)
curtl_test <- data.table(turbine = c("A", "A", "X"), track_id = "t", species = "s",
                         start = as.POSIXct(c("2026-08-01 12:00:05", "2026-09-05 12:00:05", "2026-08-01 12:00:05"), tz = tz),
                         end = as.POSIXct(c("2026-08-01 12:03:00", "2026-09-05 12:03:00", "2026-08-01 12:03:00"), tz = tz))
lat_test <- time_to_first_decline(curtl_test, scada_dt_test, 0.10, start_end_gap_sec = 10, buffer_after_end_sec = 60, cutin_rpm = 3)
jt <- curtailment_join_by_turbine_month(lat_test, tz)
stopifnot(jt[turbine == "A" & month == "2026-08", matched_start_rpm] == 1L, jt[turbine == "A" & month == "2026-09", matched_start_rpm] == 0L,
          jt[turbine == "X", pct_matched] == 0, identical(unmatched_turbine_names(curtl_test$turbine, scada_dt_test$turbinelabel), "X"))
jt[, label := "x"]
stopifnot(inherits(plot_turbine_month_heatmap(jt, "pct_matched", "label", "t", "%"), "ggplot"))
cat("test_data_file_coverage OK\n")
## ficheiro de curtailments com turbinas de outro parque
if (requireNamespace("readxl", quietly = TRUE) && requireNamespace("writexl", quietly = TRUE)) {
  m <- rbind(c("t", "", ""), c("start", "end", "turbine"),
             c("2026-09-01 10:00:00", "2026-09-01 10:02:00", "BSH1"), c("2026-09-02 10:00:00", "2026-09-02 10:02:00", "BSH5"),
             c("2026-09-03 10:00:00", "2026-09-03 10:02:00", "DZH01"))
  fx <- file.path(d, "Curtailments_X_20260901_20260930.xlsx"); writexl::write_xlsx(as.data.frame(m), fx, col_names = FALSE)
  tx_test <- flag_file_coverage(file_coverage_table(fx, read_xlsx_times), as.POSIXct("2026-07-01", tz = "UTC"), as.POSIXct("2026-11-30", tz = "UTC"),
                                check_ncol = FALSE, known_turbines = c("DZH01", "DZH02"))
  stopifnot(grepl("Only 33%", tx_test$flag), grepl("BSH", tx_test$turbines_top), tx_test$used_by_reader)
  cat("curtailments turbine flag OK\n")
}
