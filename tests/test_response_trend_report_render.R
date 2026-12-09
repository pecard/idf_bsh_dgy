## Renderiza o relatorio COMBINADO (tendencia da resposta + ativacao/margem de seguranca) com dados sinteticos e o reference docx:
## apanha erros do template e parametros em falta no YAML antes de uma corrida real. Precisa de pandoc.
suppressMessages({library(data.table); library(ggplot2); library(lubridate)})
if (!rmarkdown::pandoc_available()) { cat("pandoc nao disponivel -- teste de renderizacao saltado\n"); quit(save = "no") }
for (f in c("curtailment_response.R", "curtailment_response_latency.R", "curtailment_shutdown_time.R", "curtailment_safe_distance.R",
            "curtailment_response_trend.R", "curtailment_activation_trend.R", "report.R")) source(file.path("R", f))
set.seed(1)
tz <- "UTC"; n <- 600L
ini <- as.POSIXct("2026-07-01", tz = tz); end <- as.POSIXct("2026-11-30 23:59:59", tz = tz)
st <- as.POSIXct("2026-07-01 08:00:00", tz = tz) + sort(runif(n, 0, 150 * 86400))
tur <- sample(paste0("T", 1:3), n, TRUE)
latency_dt_test <- data.table(curtailment_id = seq_len(n), turbine = tur, track_id = paste0("a", seq_len(n)), species = "Steppe-Eagle", start = st, end = st + 120,
                              start_rpm = 12, no_data = FALSE, below_cutin = FALSE, decline_time = st + 30, latency_sec = rnorm(n, 38, 5))
tt_dt_test <- data.table(curtailment_id = seq_len(n), threshold = 2, turbine = tur, start = st, time_to_threshold_sec = pmax(20, rnorm(n, 70, 15)))
weekly_all <- list(`2` = weekly_response_trend(latency_dt_test, tt_dt_test, 2, FALSE, ini, end, tz, within_sec = 60))
weekly_turbine <- list(`2` = weekly_response_trend(latency_dt_test, tt_dt_test, 2, TRUE, ini, end, tz, within_sec = 60))
overall <- list(`2` = overall_response_summary(latency_dt_test, tt_dt_test, 2, within_sec = 60))
turbine_overall <- list(`2` = turbine_response_summary(latency_dt_test, tt_dt_test, 2, within_sec = 60))
monthly <- monthly_response_summary(latency_dt_test, tt_dt_test, 2, tz, within_sec = 60)
cp <- list(`2` = list(p = plot_response_trend_combined(weekly_all[[1]], 2, 30), h = 6.2, legend = response_trend_legend_combined(2, 30, TRUE)))
tlp <- list(w = 15.6 / 2.54, legend = response_trend_legend_turbine("latency", 2, 5, FALSE), p = plot_response_trend_by_turbine(weekly_turbine[[1]], "latency", 2, 5), h = response_trend_turbine_height(weekly_turbine[[1]]))
tsp <- list(`2` = list(w = 15.6 / 2.54, legend = response_trend_legend_turbine("shutdown", 2, 5, FALSE), p = plot_response_trend_by_turbine(weekly_turbine[[1]], "shutdown", 2, 5), h = 3))
wic <- list(`2` = list(p = plot_response_within_combined(weekly_all[[1]], 60, 30), h = 4.2, legend = response_within_legend_combined(2, 60, 30, TRUE)))
wit <- list(`2` = list(w = 15.6 / 2.54, legend = response_within_legend_turbine(2, 60, 5, FALSE), p = plot_response_within_by_turbine(weekly_turbine[[1]], 60, 5), h = 3))

## secao de ativacao: 2 parques
farms <- c("BSH", "DGY")
mk_safe <- function(farm, shift) {
  s <- data.table(farm = farm, turbine = sample(c("T1", "T2"), n, TRUE), track_id = paste0(farm, seq_len(n)), species = "Steppe-Eagle", start = st)
  s[, week_start := response_week_start(start, tz)]
  s[, `:=`(x2d = pmax(50, rnorm(.N, 400, 100)), time_to_threshold_sec = runif(.N, 30, 90) - shift, avg_speed_ms = runif(.N, 8, 14))]
  s[, min_safe_dist_m := time_to_threshold_sec * avg_speed_ms][, dist_margin_m := x2d - min_safe_dist_m][, status := ifelse(dist_margin_m > 0, "OK", "Crit")]
  s[, turbine_state := "full_speed"][]
}
act_safe <- rbindlist(list(mk_safe("BSH", 0), mk_safe("DGY", 20)))
act_orders <- act_safe[, .(farm, turbine, track_id, species, start, end = start + 100, week_start)]
grid <- response_week_grid(ini, end, tz)
w_dist <- weekly_activation_summary(act_safe, "x2d", grid, farms); w_margin <- weekly_activation_summary(act_safe, "dist_margin_m", grid, farms)
w_crit <- weekly_critical_share(act_safe, grid, farms)
act_overall <- list(distance = overall_activation_summary(act_safe, "x2d", farms), margin = overall_activation_summary(act_safe, "dist_margin_m", farms),
                    critical = act_safe[, .(n = .N, n_crit = sum(status == "Crit"), pct_crit = round(100 * mean(status == "Crit"), 1)), by = farm][data.table(farm = farms), on = "farm"])
act <- list(farms = farms, species_text = "Steppe-Eagle, Golden-Eagle",
            fig = list(p = plot_activation_combined(w_dist, w_margin, w_crit, 10), h = 7.4, legend = activation_legend_combined(10, TRUE), w = 15.6 / 2.54),
            overall = act_overall, monthly = as.data.frame(monthly_activation_summary(act_orders, act_safe, tz)),
            orders_table = data.frame(Farm = farms, `Turbines with SCADA (n)` = 3L, `Orders, all species (n)` = 800L, `Orders, priority species (n)` = 600L, `With a safe distance (n)` = 600L, check.names = FALSE),
            data_sources = data.frame(Farm = farms, Dataset = "Tracks", `Available: first` = "2026-07-01", `Available: last` = "2026-11-30", `Available: rows` = "1,000", check.names = FALSE),
            min_n = 10, rpm_threshold = 2, start_end_gap_sec = 10, speed_q = 0.95)

mk_params <- function(activation) list(
  title = "Test", project_ref = "Test WPP", farm_code = "TST", period_start = "2026-07-01", period_end = "2026-11-30", analysis_date = "2026-12-09",
  username = "Team", code_version = "test", timezone_name = tz, thresholds = 2, min_n_combined = 30, min_n_turbine = 5, ci_combined = TRUE,
  n_turbines = 3L, turbines_text = "T1, T2, T3", overall = overall, monthly = as.data.frame(monthly), weekly = lapply(weekly_all, as.data.frame),
  turbine_overall = lapply(turbine_overall, as.data.frame), combined_plots = cp, within_sec = 60, within_combined_plots = wic, within_turbine_plots = wit,
  turbine_latency_plot = tlp, turbine_shutdown_plots = tsp, decline_pct = 0.1, start_end_gap_sec = 10, buffer_after_end_sec = 60, cutin_rpm = 3,
  data_sources = data.frame(Dataset = "SCADA", `Available: first` = "-", check.names = FALSE), activation = activation, xlsx_name = "x.xlsx")

## todo parametro passado (no teste e no script real) tem de estar declarado no YAML do template
yaml_params <- names(rmarkdown::yaml_front_matter("report/response_trend_report_template.rmd")$params)
stopifnot(length(setdiff(names(mk_params(act)), yaml_params)) == 0L)
rp <- Filter(function(e) is.call(e) && identical(e[[1L]], as.name("<-")) && identical(e[[2L]], as.name("report_params")), parse("run_response_trend.R"))
stopifnot(length(rp) == 1L, length(setdiff(names(as.list(rp[[1L]][[3L]]))[-1L], yaml_params)) == 0L)

for (a in list(act, NULL)) {
  out <- file.path(tempdir(), if (is.null(a)) "Trend_noact.docx" else "Trend_act.docx")
  build_idf_report(out, mk_params(a), "report/response_trend_report_template.rmd", reference_docx = "inputs/Mod.001.05_template_documentos_gerais.docx")
  stopifnot(file.exists(out), file.size(out) > 50000)
  txt <- paste(system2("unzip", c("-p", out, "word/document.xml"), stdout = TRUE), collapse = " ")
  stopifnot(grepl("Activation and safety distance for priority species", txt, fixed = TRUE) == !is.null(a))
}
cat("test_response_trend_report_render OK\n")
