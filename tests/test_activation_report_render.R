## Renderiza o relatorio de ativacao (template + reference docx) com dados sinteticos de 2 parques: apanha erros do template
## e parametros em falta no YAML antes de uma corrida real. Precisa de pandoc.
suppressMessages({library(data.table); library(ggplot2); library(lubridate)})
if (!rmarkdown::pandoc_available()) { cat("pandoc nao disponivel -- teste de renderizacao saltado\n"); quit(save = "no") }
source("R/curtailment_response.R"); source("R/curtailment_shutdown_time.R"); source("R/curtailment_safe_distance.R")
source("R/curtailment_response_trend.R"); source("R/curtailment_activation_trend.R"); source("R/report.R")
set.seed(1)
tz <- "UTC"; farms <- c("BSH", "DGY")
n <- 400L
mk_orders <- function(farm, shift) {
  st <- as.POSIXct("2026-07-01 08:00:00", tz = tz) + sort(runif(n, 0, 120 * 86400))
  data.table(farm = farm, turbine = sample(c("T1", "T2", "T3"), n, TRUE), track_id = paste0(farm, seq_len(n)), species = "Steppe-Eagle", start = st,
             end = st + pmax(20, rnorm(n, 120 - shift, 30)), duration_sec = NA_real_, week_start = response_week_start(st, tz))
}
dur_all <- rbindlist(list(mk_orders("BSH", 0), mk_orders("DGY", 40)))
dur_all[, duration_sec := as.numeric(difftime(end, start, units = "secs"))]
safe_all <- dur_all[, .(farm, turbine, track_id, species, start, week_start)]
safe_all[, `:=`(x2d = pmax(50, rnorm(.N, 500, 120)), time_to_threshold_sec = runif(.N, 30, 90), avg_speed_ms = runif(.N, 8, 14))]
safe_all[, `:=`(min_safe_dist_m = time_to_threshold_sec * avg_speed_ms)][, dist_margin_m := x2d - min_safe_dist_m][, status := ifelse(dist_margin_m > 0, "OK", "Crit")][, turbine_state := "full_speed"]
ini <- as.POSIXct("2026-07-01", tz = tz); end <- as.POSIXct("2026-11-30 23:59:59", tz = tz)
grid <- response_week_grid(ini, end, tz)
w_dist <- weekly_activation_summary(safe_all, "x2d", grid, farms); w_dur <- weekly_activation_summary(dur_all, "duration_sec", grid, farms)
w_margin <- weekly_activation_summary(safe_all, "dist_margin_m", grid, farms); w_crit <- weekly_critical_share(safe_all, grid, farms)
o_crit <- safe_all[!is.na(status), .(n = .N, n_crit = sum(status == "Crit"), pct_crit = round(100 * mean(status == "Crit"), 1)), by = farm][data.table(farm = farms), on = "farm"]
figs <- list(distance = list(p = plot_activation_distance(w_dist, 10), h = 4.6, legend = activation_legend_distance(10, TRUE), w = 18 / 2.54),
             duration = list(p = plot_curtailment_duration(w_dur, 10), h = 4.6, legend = activation_legend_duration(10, TRUE), w = 18 / 2.54),
             margin = list(p = plot_safety_margin(w_margin, w_crit, 10), h = 6.2, legend = activation_legend_margin(10, TRUE), w = 18 / 2.54))
report_params <- list(title = "Test", project_ref = "Test WPP", farms = farms, period_start = "2026-07-01", period_end = "2026-11-30", analysis_date = "2026-12-09",
  username = "Team", code_version = "test", timezone_name = tz, min_n = 10, show_band = TRUE, species_text = "Steppe-Eagle",
  figs = figs, overall = list(distance = overall_activation_summary(safe_all, "x2d", farms), duration = overall_activation_summary(dur_all, "duration_sec", farms),
                              margin = overall_activation_summary(safe_all, "dist_margin_m", farms), critical = o_crit),
  monthly = as.data.frame(monthly_activation_summary(dur_all, safe_all, tz)),
  orders_table = data.frame(Farm = farms, `Turbines with SCADA (n)` = 3L, `Orders, all species (n)` = 400L, `Orders, priority species (n)` = 400L, `With a safe distance (n)` = 400L, check.names = FALSE),
  data_sources = data.frame(Farm = farms, Dataset = "Tracks", `Available: first` = "2026-07-01", `Available: last` = "2026-11-30", `Available: rows` = "1,000", check.names = FALSE),
  rpm_threshold = 2, start_end_gap_sec = 10, speed_q = 0.95, xlsx_name = "x.xlsx")
## todo parametro passado tem de estar declarado no YAML do template
yaml_params <- names(rmarkdown::yaml_front_matter("report/activation_trend_report_template.rmd")$params)
stopifnot(length(setdiff(names(report_params), yaml_params)) == 0L)
## e o inverso para o script real
rp <- Filter(function(e) is.call(e) && identical(e[[1L]], as.name("<-")) && identical(e[[2L]], as.name("report_params")), parse("run_activation_trend.R"))
stopifnot(length(rp) == 1L, length(setdiff(names(as.list(rp[[1L]][[3L]]))[-1L], yaml_params)) == 0L)
out <- file.path(tempdir(), "Activation_test.docx")
build_idf_report(out, report_params, "report/activation_trend_report_template.rmd", reference_docx = "inputs/Mod.001.05_template_documentos_gerais.docx")
stopifnot(file.exists(out), file.size(out) > 50000)
cat("test_activation_report_render OK (", round(file.size(out) / 1024), "KB )\n")

