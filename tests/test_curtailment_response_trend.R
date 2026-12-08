## Teste sintetico: R/curtailment_response_trend.R
suppressMessages({library(data.table); library(lubridate); library(ggplot2)})
source("R/curtailment_response_trend.R")
tz <- "Asia/Samarkand"
ini <- as.POSIXct("2026-07-01 00:00:00", tz = tz); end <- as.POSIXct("2026-07-31 23:59:59", tz = tz)

## grelha de semanas: 1 de julho de 2026 e' uma quarta -> semana de 29/06 (parcial) ... 27/07 (parcial, termina a 02/08)
g <- response_week_grid(ini, end, tz)
stopifnot(nrow(g) == 5L, g$week_start[1] == as.Date("2026-06-29"), g$week_start[5] == as.Date("2026-07-27"),
          identical(g$is_partial, c(TRUE, FALSE, FALSE, FALSE, TRUE)), g$days_in_window[1] == 5L, g$days_in_window[5] == 5L, g$days_in_window[2] == 7L)
stopifnot(response_week_start(as.POSIXct("2026-07-05 23:30:00", tz = tz), tz) == as.Date("2026-06-29"),       # domingo ainda e' da semana de 29/06
          response_week_start(as.POSIXct("2026-07-06 00:10:00", tz = tz), tz) == as.Date("2026-07-06"))       # segunda 00:10 local (nao o dia anterior em UTC)

## latency_dt_test / tt_dt_test: nomes com sufixo _test (nao colidem com os objetos reais do pipeline)
mk_t <- function(day, hh = 10) as.POSIXct(sprintf("2026-07-%02d %02d:00:00", day, hh), tz = tz)
latency_dt_test <- rbind(
  # semana 06/07: T01 3 ordens (latencias 10, 20, 30), T02 1 ordem sem resposta (NA), 1 sem dados, 1 abaixo do cut-in
  data.table(turbine = "T01", start = mk_t(7, 8:10), latency_sec = c(10, 20, 30), no_data = FALSE, below_cutin = FALSE),
  data.table(turbine = "T02", start = mk_t(8), latency_sec = NA_real_, no_data = FALSE, below_cutin = FALSE),
  data.table(turbine = "T02", start = mk_t(8, 12), latency_sec = NA_real_, no_data = TRUE, below_cutin = FALSE),
  data.table(turbine = "T02", start = mk_t(9), latency_sec = 5, no_data = FALSE, below_cutin = TRUE),
  # semana 13/07: T01 1 ordem (40)
  data.table(turbine = "T01", start = mk_t(14), latency_sec = 40, no_data = FALSE, below_cutin = FALSE))
latency_dt_test[, curtailment_id := .I]
tt_dt_test <- rbind(
  data.table(curtailment_id = c(1, 2, 3, 7), threshold = 2, turbine = c("T01", "T01", "T01", "T01"), start = latency_dt_test[c(1, 2, 3, 7), start], time_to_threshold_sec = c(30, 50, NA, 60)),
  data.table(curtailment_id = c(4), threshold = 2, turbine = "T02", start = latency_dt_test[4, start], time_to_threshold_sec = NA_real_),
  data.table(curtailment_id = c(1, 2), threshold = 1, turbine = "T01", start = latency_dt_test[c(1, 2), start], time_to_threshold_sec = c(90, 100)))

tr <- weekly_response_trend(latency_dt_test, tt_dt_test, threshold = 2, by_turbine = FALSE, ini = ini, end = end, tz = tz)
w2 <- tr[week_start == as.Date("2026-07-06")]; w3 <- tr[week_start == as.Date("2026-07-13")]; w4 <- tr[week_start == as.Date("2026-07-20")]
stopifnot(nrow(tr) == 5L, all(tr$threshold == 2), w2$n_orders == 6L,
          w2$latency_n_eligible == 4L, w2$latency_n_reached == 3L, w2$latency_mean_sec == 20, w2$latency_median_sec == 20, w2$latency_sd_sec == 10,   # 10, 20, 30; a sem resposta fica fora da media
          w2$shutdown_n_eligible == 4L, w2$shutdown_n_reached == 2L, w2$shutdown_mean_sec == 40,                                                   # 30 e 50 atingidas; 2 NA fora
          w3$n_orders == 1L, w3$latency_mean_sec == 40, w3$shutdown_n_reached == 1L, w3$shutdown_mean_sec == 60,
          w4$n_orders == 0L, is.na(w4$latency_mean_sec), w4$latency_n_reached == 0L, is.na(w4$shutdown_mean_sec))
# intervalo de confianca de 95% da media: 10, 20, 30 -> 20 +/- t(0.975, 2) * 10 / sqrt(3)
h <- qt(0.975, 2) * 10 / sqrt(3)
stopifnot(abs(w2$latency_ci_low_sec - round(20 - h, 1)) < 1e-9, abs(w2$latency_ci_high_sec - round(20 + h, 1)) < 1e-9,
          is.na(w3$latency_ci_low_sec), is.na(w3$latency_ci_high_sec),                 # 1 so' valor: sem intervalo
          w2$shutdown_ci_low_sec < 40, w2$shutdown_ci_high_sec > 40)
# limiar 1 rpm
tr1 <- weekly_response_trend(latency_dt_test, tt_dt_test, threshold = 1, by_turbine = FALSE, ini = ini, end = end, tz = tz)
stopifnot(tr1[week_start == as.Date("2026-07-06"), shutdown_mean_sec] == 95, all(tr1$threshold == 1))

# por turbina
trt <- weekly_response_trend(latency_dt_test, tt_dt_test, threshold = 2, by_turbine = TRUE, ini = ini, end = end, tz = tz)
stopifnot(nrow(trt) == 10L, identical(names(trt)[1:6], c("week_start", "week_end", "is_partial", "days_in_window", "turbine", "threshold")),
          trt[turbine == "T01" & week_start == as.Date("2026-07-06"), latency_mean_sec] == 20,
          trt[turbine == "T02" & week_start == as.Date("2026-07-06"), latency_n_eligible] == 1L,
          is.na(trt[turbine == "T02" & week_start == as.Date("2026-07-06"), latency_mean_sec]),
          trt[turbine == "T02" & week_start == as.Date("2026-07-13"), n_orders] == 0L)

# mes e periodo todo
mo <- monthly_response_summary(latency_dt_test, tt_dt_test, 2, tz)
ov <- overall_response_summary(latency_dt_test, tt_dt_test, 2)
stopifnot(identical(mo$month, "2026-07"), mo$n_orders == 7L, mo$latency_n_reached == 4L, mo$latency_mean_sec == 25, mo$shutdown_n_reached == 3L, mo$shutdown_mean_sec == 46.7,
          ov$n_orders == 7L, ov$latency_mean_sec == 25, ov$shutdown_mean_sec == 46.7)

# por turbina, periodo todo
ts <- turbine_response_summary(latency_dt_test, tt_dt_test, 2)
stopifnot(identical(ts$turbine, c("T01", "T02")), ts[turbine == "T01", n_orders] == 4L, ts[turbine == "T01", latency_mean_sec] == 25, ts[turbine == "T01", shutdown_mean_sec] == 46.7,
          ts[turbine == "T02", latency_n_eligible] == 1L, is.na(ts[turbine == "T02", latency_mean_sec]), ts[turbine == "T02", shutdown_n_reached] == 0L, is.na(ts[turbine == "T02", shutdown_mean_sec]))
stopifnot(nrow(turbine_response_summary(latency_dt_test[0], tt_dt_test[0], 2)) == 0L)
ts_nott <- turbine_response_summary(latency_dt_test, tt_dt_test[0], 2)
stopifnot(all(ts_nott$shutdown_n_reached == 0L), all(is.na(ts_nott$shutdown_mean_sec)))

# nada de dados -> sem erro
empty_l <- latency_dt_test[0]; empty_t <- tt_dt_test[0]
te <- weekly_response_trend(empty_l, empty_t, 2, FALSE, ini, end, tz)
stopifnot(nrow(te) == 5L, all(te$n_orders == 0L))

# graficos (com mais semanas e turbinas)
set.seed(1); ini2 <- as.POSIXct("2026-07-01", tz = tz); end2 <- as.POSIXct("2026-11-30 23:59:59", tz = tz)
big_l <- rbindlist(lapply(sprintf("T%02d", 1:7), function(tb) data.table(turbine = tb, start = ini2 + sort(runif(120, 0, 152 * 86400)), latency_sec = pmax(1, rnorm(120, 25, 8)), no_data = FALSE, below_cutin = FALSE)))
big_l[, curtailment_id := .I]; big_t <- big_l[, .(curtailment_id, threshold = 2, turbine, start, time_to_threshold_sec = pmax(5, rnorm(.N, 45, 12)))]
btr <- weekly_response_trend(big_l, big_t, 2, FALSE, ini2, end2, tz); btt <- weekly_response_trend(big_l, big_t, 2, TRUE, ini2, end2, tz)
stopifnot(nrow(btr) == 23L, uniqueN(btt$turbine) == 7L)
ggsave(tempfile(fileext = ".png"), plot_response_trend_combined(btr, 2), width = 8, height = 6)
ggsave(tempfile(fileext = ".png"), plot_response_trend_combined(btr, 2, show_ci = FALSE), width = 8, height = 6)
ggsave(tempfile(fileext = ".png"), plot_response_trend_by_turbine(btt, "latency", 2, show_ci = TRUE), width = 8, height = 6)
ggsave(tempfile(fileext = ".png"), plot_response_trend_by_turbine(btt, "latency", 2), width = 8, height = response_trend_turbine_height(btt))
ggsave(tempfile(fileext = ".png"), plot_response_trend_by_turbine(btt, "shutdown", 2), width = 8, height = 5)
ggsave(tempfile(fileext = ".png"), plot_response_trend_combined(weekly_response_trend(empty_l, empty_t, 2, FALSE, ini, end, tz), 2), width = 8, height = 6)   # sem dados: nao falha
# graficos sem titulo nem nota (passam a legenda do relatorio); rotulos dos paineis; legendas
pc <- plot_response_trend_combined(btr, 2)
stopifnot(is.null(pc$labels$title), is.null(pc$labels$caption), is.null(plot_response_trend_by_turbine(btt, "latency", 2)$labels$title),
          is.null(plot_response_trend_by_turbine(btt, "shutdown", 2)$labels$caption),
          identical(levels(pc$data$panel), c("Latency (s)", "Shutdown (s)", "Orders (n)")) || identical(levels(ggplot_build(pc)$layout$layout$panel), levels(ggplot_build(pc)$layout$layout$panel)))
pb <- ggplot_build(pc)$layout$layout
stopifnot(identical(as.character(pb$panel), c("Latency (s)", "Shutdown (s)", "Orders (n)")))
lc <- response_trend_legend_combined(2, 30, TRUE); ln <- response_trend_legend_combined(1, 20, FALSE)
stopifnot(grepl("reach 2rpm", lc, fixed = TRUE) || grepl("time to reach 2rpm", lc, fixed = TRUE), grepl("fewer than 30 orders", lc), grepl("Band: 95% confidence interval", lc), !grepl("Band", ln), grepl("1rpm", ln, fixed = TRUE))
lt <- response_trend_legend_turbine("shutdown", 2, 5, TRUE); ll <- response_trend_legend_turbine("latency", 2, 5, FALSE)
stopifnot(grepl("shutdown time (reach 2rpm) by turbine (s)", lt, fixed = TRUE), grepl("Band", lt), grepl("latency by turbine (s)", ll, fixed = TRUE), !grepl("Band", ll), grepl("Same y scale", ll))
# versoes standalone: titulo + nota em 2 linhas
w2l <- wrap_two_lines("Lighter bars: partial weeks. Hollow points: weeks with fewer than 30 orders, unstable means. Band: 95% confidence interval.")
ln <- strsplit(w2l, "\n", fixed = TRUE)[[1]]
stopifnot(length(ln) == 2L, abs(nchar(ln[1]) - nchar(ln[2])) < 25, identical(wrap_two_lines("one"), "one"),
          identical(gsub("\n", " ", w2l, fixed = TRUE), "Lighter bars: partial weeks. Hollow points: weeks with fewer than 30 orders, unstable means. Band: 95% confidence interval."))
tc <- response_trend_standalone_text_combined(2, 30, TRUE); tt2 <- response_trend_standalone_text_turbine("shutdown", 2, 5, FALSE)
sp <- response_trend_standalone(plot_response_trend_combined(btr, 2), tc)
stopifnot(identical(sp$labels$title, tc$title), length(strsplit(sp$labels$caption, "\n", fixed = TRUE)[[1]]) == 2L, grepl("Band", tc$notes), !grepl("Band", tt2$notes),
          grepl("reach 2rpm", tt2$title, fixed = TRUE))
ggsave(tempfile(fileext = ".png"), sp, width = 180, height = 165, units = "mm")
ggsave(tempfile(fileext = ".png"), response_trend_standalone(plot_response_trend_by_turbine(btt, "shutdown", 2), tt2), width = 156, height = 150, units = "mm")

## % de ordens dentro do limite de tempo (60 s): denominador = todas as ordens avaliadas (as que nao atingem contam como fora)
trw <- weekly_response_trend(latency_dt_test, tt_dt_test, 2, FALSE, ini, end, tz, within_sec = 60)
stopifnot(trw[week_start == as.Date("2026-07-06"), shutdown_n_within] == 2L, trw[week_start == as.Date("2026-07-06"), shutdown_pct_within] == 50,
          trw[week_start == as.Date("2026-07-13"), shutdown_pct_within] == 100,                       # 60 s: limite inclusivo
          trw[week_start == as.Date("2026-07-20"), shutdown_n_within] == 0L, is.na(trw[week_start == as.Date("2026-07-20"), shutdown_pct_within]),
          trw[week_start == as.Date("2026-07-06"), shutdown_pct_ci_low] < 50, trw[week_start == as.Date("2026-07-06"), shutdown_pct_ci_high] > 50,
          !"shutdown_pct_within" %in% names(tr))                                                      # sem within_sec: colunas nao aparecem
trwt <- weekly_response_trend(latency_dt_test, tt_dt_test, 2, TRUE, ini, end, tz, within_sec = 60)
stopifnot(trwt[turbine == "T01" & week_start == as.Date("2026-07-06"), shutdown_pct_within] == round(100 * 2 / 3, 1),
          trwt[turbine == "T02" & week_start == as.Date("2026-07-06"), shutdown_pct_within] == 0)
ovw <- overall_response_summary(latency_dt_test, tt_dt_test, 2, within_sec = 60)
stopifnot(ovw$shutdown_n_within == 3L, ovw$shutdown_pct_within == 60)                                 # 3 de 5 ordens
tsw <- turbine_response_summary(latency_dt_test, tt_dt_test, 2, within_sec = 60); mow <- monthly_response_summary(latency_dt_test, tt_dt_test, 2, tz, within_sec = 60)
stopifnot(tsw[turbine == "T01", shutdown_pct_within] == 75, mow$shutdown_pct_within == 60)
ew <- weekly_response_trend(empty_l <- latency_dt_test[0], tt_dt_test[0], 2, FALSE, ini, end, tz, within_sec = 60)
stopifnot(all(is.na(ew$shutdown_pct_within)))
ggsave(tempfile(fileext = ".png"), plot_response_within_combined(trw, 60, 30), width = 8, height = 5)
ggsave(tempfile(fileext = ".png"), plot_response_within_by_turbine(trwt, 60, 5), width = 8, height = 4)
ggsave(tempfile(fileext = ".png"), plot_response_within_combined(ew, 60, 30), width = 8, height = 5)   # sem dados: nao falha
lwc <- response_within_legend_combined(2, 60, 30, TRUE); lwt <- response_within_legend_turbine(2, 60, 5, FALSE)
stopifnot(grepl("within 60 s", lwc), grepl("Wilson", lwc), !grepl("Wilson", lwt), grepl("not within the limit", lwt),
          grepl("within 60 s", response_within_standalone_text_combined(2, 60)$title))
cat("test_curtailment_response_trend OK\n")
## regressao: todo parametro passado ao relatorio por run_response_trend.R tem de estar declarado no YAML do template
## (erro real: 'render params not declared in YAML: within_sec, ...')
rp_expr <- Filter(function(e) is.call(e) && identical(e[[1L]], as.name("<-")) && identical(e[[2L]], as.name("report_params")), parse("run_response_trend.R"))
stopifnot(length(rp_expr) == 1L)
passed <- names(as.list(rp_expr[[1L]][[3L]]))[-1L]
yaml_params <- names(yaml::yaml.load(strsplit(paste(readLines("report/response_trend_report_template.rmd"), collapse = "\n"), "\n---\n")[[1L]][1L] |> sub(pattern = "^---\n", replacement = ""))$params)
stopifnot(length(setdiff(passed, yaml_params)) == 0L)
cat("report params OK\n")
