## Teste de R/curtailment_activation_trend.R com dados sinteticos (nomes _test; nao tocam nos objetos reais do pipeline)
suppressMessages({library(data.table); library(ggplot2); library(lubridate)})
source("R/curtailment_response.R"); source("R/curtailment_shutdown_time.R"); source("R/curtailment_safe_distance.R")
source("R/curtailment_response_trend.R"); source("R/curtailment_activation_trend.R")
tz <- "UTC"
mk <- function(d, h = 10, m = 0, s = 0) as.POSIXct(sprintf("2026-07-%02d %02d:%02d:%02d", d, h, m, s), tz = tz)

## SCADA: turbina T1 a 12 rpm ate ao start, desce para 1 rpm em 40 s
scada_one <- function(start, label, secs_to_stop) {
  t <- start + seq(-10, 120, by = 2)
  data.table(turbinelabel = label, datetime = t, readingname = "RPM", value = pmax(1, 12 - 11 * pmax(0, as.numeric(t - start)) / secs_to_stop))
}
scada_dt_test <- rbind(scada_one(mk(7), "T1", 40), scada_one(mk(14), "T1", 40), scada_one(mk(8), "T2", 60))
curtl_dt_test <- data.table(turbine = c("T1", "T1", "T2"), track_id = c("a", "b", "c"), species = c("Steppe-Eagle", "Steppe-Eagle", "Steppe-Eagle"),
                            start = c(mk(7), mk(14), mk(8)), end = c(mk(7, 10, 2), mk(14, 10, 1), mk(8, 10, 3)))
mk_track <- function(id, d0, speed) data.table(track_id = id, timestamp = mk(7) + 0:3, dist = d0 - 20 * (0:3), speed_ms = speed + c(0, 0.1, 0.2, 0.3))
track_dt_test <- rbind(mk_track("a", 400, 10), mk_track("b", 200, 10), mk_track("c", 500, 12))

o <- build_activation_orders(curtl_dt_test, scada_dt_test, track_dt_test, "FARM1", tz, rotor_radius_m = 0, start_end_gap_sec = 5, rpm_threshold = 2)
stopifnot(nrow(o$orders) == 3L, !"duration_sec" %in% names(o$orders), o$orders$week_start[1] == as.Date("2026-07-06"),
          nrow(o$safe) == 3L, setequal(o$safe$x2d, c(400, 200, 500)), all(o$safe$farm == "FARM1"),
          all(c("dist_margin_m", "status", "week_start") %in% names(o$safe)))
## T1 (40 s ate 2 rpm... ) margem = x2d - tempo * velocidade: ave "b" a 200 m com paragem em ~36 s a 10 m/s -> critico
stopifnot(o$safe[track_id == "b", status] == "Crit", o$safe[track_id == "a", status] == "OK")

## sem tracks / sem ordens: devolve tabelas vazias sem falhar
oe <- build_activation_orders(curtl_dt_test, scada_dt_test, track_dt_test[0], "FARM1", tz, rotor_radius_m = 0)
stopifnot(nrow(oe$orders) == 3L, nrow(oe$safe) == 0L)
oz <- build_activation_orders(curtl_dt_test[0], scada_dt_test, track_dt_test, "FARM1", tz, rotor_radius_m = 0)
stopifnot(nrow(oz$orders) == 0L, nrow(oz$safe) == 0L)

## dois parques
o2 <- build_activation_orders(curtl_dt_test, scada_dt_test, track_dt_test, "FARM2", tz, rotor_radius_m = 0, start_end_gap_sec = 5)
ord_all <- rbind(o$orders, o2$orders); safe_all <- rbind(o$safe, o2$safe)
grid <- response_week_grid(as.POSIXct("2026-07-01", tz = tz), as.POSIXct("2026-07-31 23:59:59", tz = tz), tz)
wd <- weekly_activation_summary(safe_all, "x2d", grid, c("FARM1", "FARM2"))
stopifnot(nrow(wd) == 2L * nrow(grid), wd[farm == "FARM1" & week_start == as.Date("2026-07-06"), n] == 2L,
          wd[farm == "FARM1" & week_start == as.Date("2026-07-06"), median] == 450,                  # mediana de 400 e 500
          wd[farm == "FARM1" & week_start == as.Date("2026-07-27"), n] == 0L, is.na(wd[farm == "FARM1" & week_start == as.Date("2026-07-27"), median]))
wm <- weekly_activation_summary(safe_all, "dist_margin_m", grid, c("FARM1", "FARM2"))
wc <- weekly_critical_share(safe_all, grid, c("FARM1", "FARM2"))
cw <- wc[farm == "FARM1" & week_start == as.Date("2026-07-13")]
stopifnot(cw$n == 1L, cw$n_crit == 1L, cw$pct_crit == 100, cw$ci_low > 0, cw$ci_low < 100, is.na(wc[farm == "FARM1" & week_start == as.Date("2026-07-27"), pct_crit]))
ov <- overall_activation_summary(safe_all, "x2d", c("FARM1", "FARM2", "FARM3"))
stopifnot(ov[farm == "FARM1", n] == 3L, ov[farm == "FARM3", n] == 0L, is.na(ov[farm == "FARM3", median]))
mon_test <- monthly_activation_summary(ord_all, safe_all, tz)
stopifnot(mon_test[farm == "FARM1" & month == "2026-07", orders] == 3L, mon_test[farm == "FARM1" & month == "2026-07", orders_with_track] == 3L,
          mon_test[farm == "FARM1" & month == "2026-07", critical_n] == sum(o$safe$status == "Crit"), !"duration_median_sec" %in% names(mon_test))

p_comb <- plot_activation_combined(wd, wm, wc, 2)
stopifnot(inherits(p_comb, "ggplot"), setequal(levels(p_comb$data$panel), c("Activation distance (m)", "Safety margin (m)", "Critical orders (%)", "Orders (n)")))
ggsave(tempfile(fileext = ".png"), p_comb, width = 8, height = 7)
ggsave(tempfile(fileext = ".png"), plot_activation_combined(wd, wm, wc, 2, show_band = FALSE), width = 8, height = 7)
wempty <- weekly_activation_summary(safe_all[0], "x2d", grid, c("FARM1", "FARM2"))
ggsave(tempfile(fileext = ".png"), plot_activation_combined(wempty, weekly_activation_summary(safe_all[0], "dist_margin_m", grid, c("FARM1", "FARM2")),
                                                            weekly_critical_share(safe_all[0], grid, c("FARM1", "FARM2")), 2), width = 8, height = 7)   # sem dados: nao falha
tx <- activation_standalone_text(10, TRUE); sp <- response_trend_standalone(p_comb, tx)
stopifnot(grepl("Priority species", tx$notes), identical(sp$labels$title, tx$title), grepl("Wilson", activation_legend_combined(10, TRUE)), !grepl("Bands", activation_legend_combined(10, FALSE)))
cat("test_curtailment_activation_trend OK\n")
