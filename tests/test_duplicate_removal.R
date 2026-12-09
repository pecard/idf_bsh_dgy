## Procedimento central de duplicados na leitura (R/read_utils.R): por chave de registo e por conteudo de ficheiro
suppressMessages({library(data.table)})
source("R/read_utils.R")

## 1. remove_duplicate_records(): mesma chave com coluna derivada diferente -> fica a 1a
hb_test <- data.table(idf = c("A", "A", "B"), timestamp = as.POSIXct(c("2026-09-01 10:00:00", "2026-09-01 10:00:00", "2026-09-01 10:00:00"), tz = "UTC"), min_hb = c(5, 7, 5))
msg <- capture.output(out_test <- remove_duplicate_records(hb_test, c("idf", "timestamp"), "Heartbeats"), type = "message")
stopifnot(nrow(out_test) == 2L, out_test[idf == "A", min_hb] == 5, any(grepl("1 linha", msg)))
## sem duplicados: sem mensagem; coluna-chave em falta: dados intactos e aviso
msg0 <- capture.output(o2 <- remove_duplicate_records(out_test, c("idf", "timestamp"), "H"), type = "message"); stopifnot(length(msg0) == 0L, nrow(o2) == 2L)
msg1 <- capture.output(o3 <- remove_duplicate_records(out_test, c("idf", "xx"), "H"), type = "message"); stopifnot(nrow(o3) == 2L, any(grepl("saltada", msg1)))

## 2. ficheiros com conteudo identico e nomes diferentes -> fica so' o 1o; vazios nao contam
d <- tempfile(); dir.create(d)
writeLines(c("a,b", "1,2"), file.path(d, "Heartbeats_DGY_20260901_20260930.csv"))
file.copy(file.path(d, "Heartbeats_DGY_20260901_20260930.csv"), file.path(d, "Heartbeats_DGY_20250901_20260930.csv"))
writeLines(c("a,b", "3,4"), file.path(d, "Heartbeats_DGY_20261001_20261031.csv"))
file.create(file.path(d, "Heartbeats_DGY_vazio1.csv"), file.path(d, "Heartbeats_DGY_vazio2.csv"))
msg2 <- capture.output(fl <- list_files_multi_dir(d, "Heartbeats_DGY.+csv"), type = "message")
stopifnot(length(fl) == 4L,
          sum(grepl("20260901_20260930|20250901_20260930", basename(fl))) == 1L, any(grepl("CONTEUDO IDENTICO", msg2)))

## 3. leitores: o mesmo registo em 2 ficheiros diferentes (periodos sobrepostos) e' lido uma so' vez
for (p in c("janitor", "lubridate")) if (!requireNamespace(p, quietly = TRUE)) { cat("pacote em falta:", p, "-- passos 3 saltados\n"); quit(save = "no") }
suppressMessages({library(janitor); library(lubridate)})
source("R/read_scada.R"); source("R/read_heartbeats.R")
tz <- "Asia/Samarkand"; d2 <- tempfile(); dir.create(d2)
sc1 <- data.frame(LogTimestamp = c("2026-09-01 10:00:00", "2026-09-01 10:00:10"), TurbineLabel = "DZH01", ReadingName = "RPM", Value = c(12, 11))
sc2 <- data.frame(LogTimestamp = c("2026-09-01 10:00:10", "2026-09-01 10:00:20"), TurbineLabel = "DZH01", ReadingName = "RPM", Value = c(11, 10))
write.csv(sc1, file.path(d2, "SCADA_DGY_a.csv"), row.names = FALSE); write.csv(sc2, file.path(d2, "SCADA_DGY_b.csv"), row.names = FALSE)
sd_test <- suppressMessages(read_scada_data(d2, "(SCADA_.*DGY.*csv)", tz = tz, farm_pattern = "DGY"))
stopifnot(nrow(sd_test) == 3L)
hb1 <- data.frame(instance_name = "TIE-1", timestamp = c("2026-09-01 10:00:00", "2026-09-01 10:30:00"), timestamp_utc = "x", previous_timestamp_utc = "y", minutes_between_heartbeats = c(5, 30))
hb2 <- data.frame(instance_name = "TIE-1", timestamp = c("2026-09-01 10:30:00", "2026-09-01 11:00:00"), timestamp_utc = "x", previous_timestamp_utc = "y", minutes_between_heartbeats = c(31, 30))
write.csv(hb1, file.path(d2, "Heartbeats_DGY_a.csv"), row.names = FALSE); write.csv(hb2, file.path(d2, "Heartbeats_DGY_b.csv"), row.names = FALSE)
hbd_test <- suppressMessages(read_heartbeats_data(d2, "Heartbeats_DGY.+csv", tz = tz))
stopifnot(nrow(hbd_test) == 3L)
cat("\nProcedimento de duplicados na leitura -- OK\n")
