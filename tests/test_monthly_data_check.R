## Teste sintetico: R/monthly_data_check.R
suppressMessages({library(data.table); library(lubridate)})
source("R/monthly_report_utils.R"); source("R/monthly_data_check.R")
tz <- "Asia/Samarkand"
## nomes de ficheiros com datas (varias convencoes), sem ler nada
fd <- file_name_dates(c("SCADA_ZRF_20260801_20260815.csv", "Heartbeats_BSH_20261105_x.csv", "SCADA_BSH014_20260816_20260831_BSH.csv", "Coverage_Curtailments_BSH.csv", "x_2026131_y.csv"))
stopifnot(fd$n_files == 5L, fd$first == as.Date("2026-08-01"), fd$last == as.Date("2026-11-05"))
stopifnot(is.na(file_name_dates("nodate.csv")$first))

mk <- function(from, to, n, unit) { t <- seq(as.POSIXct(from, tz = tz), as.POSIXct(to, tz = tz), length.out = n); data.table(timestamp = t, unit = unit) }
## ago completo, set com buracos, out so' a 1.a quinzena, nov sem dados; ago com 4 unidades, set com 2
dt_test <- rbind(
  mk("2026-08-01 00:30", "2026-08-31 23:00", 3000, rep(1:4, length.out = 3000)),
  rbind(mk("2026-09-01 01:00", "2026-09-09 23:00", 800, 1), mk("2026-09-20 01:00", "2026-09-30 23:00", 800, 2)),
  mk("2026-10-01 01:00", "2026-10-15 12:00", 1500, 1))
cov <- monthly_dataset_coverage(dt_test, "timestamp", "unit", c("2026-08", "2026-09", "2026-10", "2026-11"), tz)
stopifnot(identical(cov$rows, c(3000L, 1600L, 1500L, 0L)), cov$days_in_month[1] == 31L, cov$days_with_data[1] == 31L, cov$pct_days[1] == 100)
stopifnot(cov$flag[1] == "OK", grepl("Gaps", cov$flag[2]), grepl("Fewer units", cov$flag[2]), grepl("Ends before the month end", cov$flag[3]),
          grepl("Gaps", cov$flag[3]), cov$flag[4] == "No data", is.na(cov$first[4]), cov$n_units[2] == 2L)
## sem coluna de unidades: n_units NA e sem a bandeira de unidades
cov2 <- monthly_dataset_coverage(dt_test, "timestamp", NULL, c("2026-08"), tz)
stopifnot(is.na(cov2$n_units), cov2$flag == "OK")
## um mes que comeca tarde
late <- mk("2026-08-05 00:00", "2026-08-31 23:30", 500, 1)
stopifnot(grepl("Starts after the month start", monthly_dataset_coverage(late, "timestamp", "unit", "2026-08", tz)$flag))
cat("test_monthly_data_check OK\n")
