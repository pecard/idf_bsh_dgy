##
## Evolucao SEMANAL da latencia de resposta e do tempo ate atingir um limiar de RPM
##
## Agrega, por semana (segunda a domingo, no fuso do parque), os resultados POR CURTAILMENT que o
## pipeline ja calcula:
##   - latency_dt: time_to_first_decline()  (R/curtailment_response_latency.R)
##       latency_sec = tempo desde o start da ordem ate' a 1.a leitura SCADA com queda de RPM >=
##       decline_pct_threshold face ao RPM no start (NA = sem queda dentro da janela de procura)
##   - tt_dt: time_to_rpm_thresholds()  (R/curtailment_shutdown_time.R)
##       time_to_threshold_sec = tempo ate' RPM <= limiar (2, 1 ou 0 rpm); NA = limiar nao atingido
## sem recalcular a logica base. As duas medidas tem universos de avaliacao proprios, herdados das
## funcoes de origem:
##   - latencia: ordens com RPM fiavel no start (no_data == FALSE) e acima do cut-in (below_cutin == FALSE);
##     a media/mediana so' inclui as que atingiram a queda (as restantes sao "sem resposta");
##   - tempo ate' ao limiar: ordens com RPM fiavel no start e RPM >= cut-in; a media/mediana so'
##     inclui as que atingiram o limiar.
## Cada semana mostra a media, a mediana, o desvio padrao e o n.o de ordens de cada medida: com poucas
## ordens por semana a media e' instavel, por isso o n acompanha sempre o valor.
##
## Semanas: segunda-feira a domingo (week_start = 1), fuso do parque. A primeira e a ultima semana
## podem ser parciais (so' contam as ordens dentro de [ini, end]): is_partial.
##
## Depende de: data.table, lubridate, ggplot2
##

## Segunda-feira da semana de cada instante (POSIXct), no fuso tz
response_week_start <- function(x, tz) {
  if (length(x) == 0L) return(as.Date(character()))
  lubridate::floor_date(as.Date(x, tz = tz), unit = "week", week_start = 1)
}

## Todas as semanas (inicio) entre ini e end (Date ou POSIXct), com is_partial e n.o de dias na janela
response_week_grid <- function(ini, end, tz) {
  ini_d <- as.Date(ini, tz = tz); end_d <- as.Date(end, tz = tz)
  starts <- seq(response_week_start(ini, tz), response_week_start(end, tz), by = 7)
  data.table::data.table(
    week_start = starts,
    days_in_window = as.integer(pmin(starts + 6L, end_d) - pmax(starts, ini_d)) + 1L,
    is_partial = starts < ini_d | (starts + 6L) > end_d
  )
}

## Resumo semanal de UMA medida (por semana, e opcionalmente por turbina).
##   x: data.table com turbine, week_start, value (NA = nao atingido) e `eligible` (logico: universo avaliado)
##   Devolve week_start [, turbine], n_eligible, n_reached, mean/median/sd (so' das atingidas)
.mean_ci <- function(v, level = 0.95) {
  n <- length(v)
  if (n < 2L) return(c(NA_real_, NA_real_))
  h <- stats::qt(1 - (1 - level) / 2, df = n - 1L) * stats::sd(v) / sqrt(n)
  round(c(mean(v) - h, mean(v) + h), 1)
}

.summarise_trend_measure <- function(x, by_turbine, prefix) {
  by <- if (by_turbine) c("week_start", "turbine") else "week_start"
  cols <- paste0(prefix, c("_n_eligible", "_n_reached", "_mean_sec", "_median_sec", "_sd_sec", "_ci_low_sec", "_ci_high_sec"))
  if (nrow(x) == 0L) {                           # sem dados: tabela vazia com as colunas certas (evita avisos do data.table)
    e <- data.table::data.table(week_start = x$week_start[0L])
    if (by_turbine) e[, turbine := character()]
    e[, (cols) := list(integer(), integer(), numeric(), numeric(), numeric(), numeric(), numeric())]
    return(e[])
  }
  out <- x[, .(
    n_eligible = sum(eligible),
    n_reached = sum(eligible & !is.na(value)),
    mean = if (any(eligible & !is.na(value))) round(mean(value[eligible & !is.na(value)]), 1) else NA_real_,
    median = if (any(eligible & !is.na(value))) round(stats::median(value[eligible & !is.na(value)]), 1) else NA_real_,
    sd = if (sum(eligible & !is.na(value)) > 1L) round(stats::sd(value[eligible & !is.na(value)]), 1) else NA_real_,
    ## intervalo de confianca de 95% da MEDIA (t de Student; precisa de >= 2 valores): media +/- t * sd / sqrt(n)
    ci_low = .mean_ci(value[eligible & !is.na(value)])[1L],
    ci_high = .mean_ci(value[eligible & !is.na(value)])[2L]
  ), by = by]
  data.table::setnames(out, c("n_eligible", "n_reached", "mean", "median", "sd", "ci_low", "ci_high"), cols)
  out[]
}

## Intervalo de Wilson (95%) de uma proporcao k/n, em % (melhor do que o de Wald com n pequeno ou proporcao perto de 0/100)
.wilson_pct <- function(k, n, z = 1.96) {
  if (is.na(n) || n == 0L) return(c(NA_real_, NA_real_))
  p <- k / n; d <- 1 + z^2 / n
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  round(100 * pmax(0, pmin(1, c((p + z^2 / (2 * n)) / d - h, (p + z^2 / (2 * n)) / d + h))), 1)
}

## % de ordens que atingem o limiar em ate' within_sec segundos (tempo ate' ao limiar <= within_sec). Denominador: TODAS as
## ordens avaliadas (eligible), incluindo as que nunca atingiram o limiar (contam como "fora"). x: value (NA = nao atingido),
## eligible, e as colunas de `by`. Devolve by + shutdown_n_within, shutdown_pct_within, shutdown_pct_ci_low, shutdown_pct_ci_high.
.within_by <- function(x, by, within_sec) {
  cols <- c("shutdown_n_within", "shutdown_pct_within", "shutdown_pct_ci_low", "shutdown_pct_ci_high")
  if (nrow(x) == 0L) {
    e <- x[0L, by, with = FALSE]
    e[, (cols) := list(integer(), numeric(), numeric(), numeric())]
    return(e[])
  }
  out <- x[, {
    n <- sum(eligible); k <- sum(eligible & !is.na(value) & value <= within_sec); ci <- .wilson_pct(k, n)
    list(shutdown_n_within = k, shutdown_pct_within = if (n > 0L) round(100 * k / n, 1) else NA_real_, shutdown_pct_ci_low = ci[1L], shutdown_pct_ci_high = ci[2L])
  }, by = by]
  out[]
}

## Tendencia semanal da latencia e do tempo ate' ao limiar `threshold` (rpm).
##   latency_dt, tt_dt: ver acima. by_turbine = FALSE: todas as turbinas em conjunto; TRUE: por turbina.
##   ini, end: janela da analise (POSIXct); tz: fuso do parque.
## Semanas sem ordens ficam com n = 0 e medias NA (a linha do grafico quebra, nao assume zero).
## Colunas: week_start, week_end, is_partial, days_in_window, [turbine,] n_orders (todas as ordens da
## semana), latency_*, shutdown_* (prefixos), threshold.
weekly_response_trend <- function(latency_dt, tt_dt, threshold = 2, by_turbine = FALSE, ini, end, tz, within_sec = NULL) {
  lat <- data.table::as.data.table(latency_dt)
  th <- threshold
  tt <- data.table::as.data.table(tt_dt)[threshold == th]
  grid <- response_week_grid(ini, end, tz)
  turbines <- sort(unique(c(lat$turbine, tt$turbine)))

  empty_x <- data.table::data.table(turbine = character(), week_start = as.Date(character()), value = numeric(), eligible = logical())
  lat_x <- if (nrow(lat) == 0L) empty_x else lat[, .(turbine, week_start = response_week_start(start, tz), value = latency_sec,
                                                      eligible = !no_data & !below_cutin)]
  tt_x <- if (nrow(tt) == 0L) empty_x else tt[, .(turbine, week_start = response_week_start(start, tz), value = time_to_threshold_sec, eligible = TRUE)]
  n_x <- if (nrow(lat) == 0L) empty_x[, .(turbine, week_start)] else lat[, .(turbine, week_start = response_week_start(start, tz))]

  by <- if (by_turbine) c("week_start", "turbine") else "week_start"
  full <- if (by_turbine) data.table::CJ(week_start = grid$week_start, turbine = turbines) else data.table::data.table(week_start = grid$week_start)
  n_orders <- if (nrow(n_x) == 0L) data.table::data.table(week_start = as.Date(character()), turbine = character(), n_orders = integer())[, c(by, "n_orders"), with = FALSE] else n_x[, .(n_orders = .N), by = by]

  out <- merge(full, n_orders, by = by, all.x = TRUE)
  out <- merge(out, .summarise_trend_measure(lat_x, by_turbine, "latency"), by = by, all.x = TRUE)
  out <- merge(out, .summarise_trend_measure(tt_x, by_turbine, "shutdown"), by = by, all.x = TRUE)
  if (!is.null(within_sec)) out <- merge(out, .within_by(tt_x, by, within_sec), by = by, all.x = TRUE)
  for (col in c("n_orders", grep("_n_(eligible|reached|within)$", names(out), value = TRUE))) {
    data.table::set(out, which(is.na(out[[col]])), col, 0L)
  }
  out <- merge(grid, out, by = "week_start")
  out[, week_end := week_start + 6L]
  out[, threshold := th]
  data.table::setcolorder(out, c("week_start", "week_end", "is_partial", "days_in_window", if (by_turbine) "turbine", "threshold", "n_orders"))
  data.table::setorderv(out, c(if (by_turbine) "turbine", "week_start"))
  out[]
}

## Resumo por MES de calendario (todas as turbinas), no mesmo universo e com as mesmas medidas.
monthly_response_summary <- function(latency_dt, tt_dt, threshold = 2, tz, within_sec = NULL) {
  lat <- data.table::as.data.table(latency_dt)
  th <- threshold
  tt <- data.table::as.data.table(tt_dt)[threshold == th]
  mon <- function(x) format(as.Date(x, tz = tz), "%Y-%m")
  e_m <- data.table::data.table(week_start = character(), turbine = character(), value = numeric(), eligible = logical())
  lat_x <- if (nrow(lat) == 0L) e_m else lat[, .(week_start = mon(start), turbine, value = latency_sec, eligible = !no_data & !below_cutin)]
  tt_x <- if (nrow(tt) == 0L) e_m else tt[, .(week_start = mon(start), turbine, value = time_to_threshold_sec, eligible = TRUE)]
  n_o <- if (nrow(lat) == 0L) data.table::data.table(week_start = character(), n_orders = integer()) else lat[, .(n_orders = .N), by = .(week_start = mon(start))]
  out <- merge(n_o, .summarise_trend_measure(lat_x, FALSE, "latency"), by = "week_start", all = TRUE)
  out <- merge(out, .summarise_trend_measure(tt_x, FALSE, "shutdown"), by = "week_start", all = TRUE)
  if (!is.null(within_sec)) out <- merge(out, .within_by(tt_x, "week_start", within_sec), by = "week_start", all.x = TRUE)
  data.table::setnames(out, "week_start", "month")
  out[, threshold := th]
  data.table::setorder(out, month)
  out[]
}

## Resumo do periodo todo (todas as turbinas): n.o de ordens e medidas
overall_response_summary <- function(latency_dt, tt_dt, threshold = 2, within_sec = NULL) {
  lat <- data.table::as.data.table(latency_dt)
  th <- threshold
  tt <- data.table::as.data.table(tt_dt)[threshold == th]
  l <- .summarise_trend_measure(lat[, .(turbine, week_start = rep(1L, .N), value = latency_sec, eligible = !no_data & !below_cutin)], FALSE, "latency")
  s <- .summarise_trend_measure(tt[, .(turbine, week_start = rep(1L, .N), value = time_to_threshold_sec, eligible = TRUE)], FALSE, "shutdown")
  one <- function(x, prefix) {                  # 1 linha; sem dados: n = 0 e medidas NA
    if (nrow(x) > 0L) return(x[, -"week_start"])
    z <- data.table::data.table(0L, 0L, NA_real_, NA_real_, NA_real_, NA_real_, NA_real_)
    data.table::setnames(z, paste0(prefix, c("_n_eligible", "_n_reached", "_mean_sec", "_median_sec", "_sd_sec", "_ci_low_sec", "_ci_high_sec")))
    z
  }
  out <- cbind(data.table::data.table(n_orders = nrow(lat), threshold = th), one(l, "latency"), one(s, "shutdown"))
  if (!is.null(within_sec)) {
    w <- .within_by(tt[, .(turbine, g = rep(1L, .N), value = time_to_threshold_sec, eligible = TRUE)], "g", within_sec)
    out <- if (nrow(w) > 0L) cbind(out, w[, -"g"]) else cbind(out, data.table::data.table(shutdown_n_within = 0L, shutdown_pct_within = NA_real_, shutdown_pct_ci_low = NA_real_, shutdown_pct_ci_high = NA_real_))
  }
  out[]
}

## Resumo por TURBINA do periodo todo (mesmo universo e medidas)
turbine_response_summary <- function(latency_dt, tt_dt, threshold = 2, within_sec = NULL) {
  lat <- data.table::as.data.table(latency_dt)
  th <- threshold
  tt <- data.table::as.data.table(tt_dt)[threshold == th]
  if (nrow(lat) == 0L) {
    return(data.table::data.table(turbine = character(), n_orders = integer(), threshold = numeric()))
  }
  l <- .summarise_trend_measure(lat[, .(turbine, week_start = rep(1L, .N), value = latency_sec, eligible = !no_data & !below_cutin)], TRUE, "latency")
  s <- if (nrow(tt) == 0L) NULL else .summarise_trend_measure(tt[, .(turbine, week_start = rep(1L, .N), value = time_to_threshold_sec, eligible = TRUE)], TRUE, "shutdown")
  out <- merge(lat[, .(n_orders = .N), by = turbine], l[, -"week_start"], by = "turbine", all.x = TRUE)
  out <- if (is.null(s)) {
    out[, c("shutdown_n_eligible", "shutdown_n_reached") := list(0L, 0L)]
    out[, c("shutdown_mean_sec", "shutdown_median_sec", "shutdown_sd_sec", "shutdown_ci_low_sec", "shutdown_ci_high_sec") := list(NA_real_, NA_real_, NA_real_, NA_real_, NA_real_)]
  } else merge(out, s[, -"week_start"], by = "turbine", all.x = TRUE)
  if (!is.null(within_sec)) out <- merge(out, .within_by(tt[, .(turbine, value = time_to_threshold_sec, eligible = TRUE)], "turbine", within_sec), by = "turbine", all.x = TRUE)
  out[, threshold := th]
  data.table::setorder(out, turbine)
  out[]
}

.trend_theme <- function() {
  ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 6.5),
                   legend.position = "bottom", panel.grid.minor = ggplot2::element_blank())
}

## Tendencia COMBINADA (todas as turbinas): 3 paineis -- media semanal da latencia, media semanal do
## tempo ate' ao limiar, e n.o de ordens avaliadas. show_ci = TRUE: banda do intervalo de confianca de 95%
## da media semanal (t de Student, ordens tratadas como independentes -- ordens do mesmo evento/dia sao
## correlacionadas, por isso a banda e' otimista; limite inferior cortado em 0 s so' no desenho).
## Pontos ocos = semanas com menos de min_n ordens atingidas (media instavel). Sem alisamento: so' a linha descritiva.
plot_response_trend_combined <- function(trend, threshold = 2, min_n = 30, date_breaks = "2 weeks", show_ci = TRUE) {
  t <- data.table::copy(trend)
  mk <- function(prefix, label) {
    data.table::data.table(week_start = t$week_start, panel = label, value = t[[paste0(prefix, "_mean_sec")]],
                           lo = pmax(0, t[[paste0(prefix, "_ci_low_sec")]]), hi = t[[paste0(prefix, "_ci_high_sec")]],
                           n = t[[paste0(prefix, "_n_reached")]], partial = t$is_partial)
  }
  lab_l <- "Latency (s)"
  lab_s <- "Shutdown (s)"
  lab_n <- "Orders (n)"
  d <- rbind(mk("latency", lab_l), mk("shutdown", lab_s))
  d[, stable := !is.na(n) & n >= min_n]
  d[, panel := factor(panel, levels = c(lab_l, lab_s, lab_n))]
  n_d <- data.table::data.table(week_start = t$week_start, panel = factor(lab_n, levels = levels(d$panel)), value = t$n_orders, partial = t$is_partial)

  p <- ggplot2::ggplot(d, ggplot2::aes(x = week_start, y = value)) +
    ggplot2::geom_col(data = n_d, ggplot2::aes(alpha = partial), width = 5, fill = "#9DB4D0") +
    {if (show_ci) ggplot2::geom_ribbon(data = d[!is.na(lo) & !is.na(hi)], ggplot2::aes(ymin = lo, ymax = hi, group = 1), fill = "#4C72B0", alpha = 0.22, colour = NA)} +
    ggplot2::geom_line(data = d[!is.na(value)], colour = "#4C72B0", linewidth = 0.5) +
    ggplot2::geom_point(data = d[!is.na(value)], ggplot2::aes(shape = stable), colour = "#2B5C8A", size = 1.8, fill = "white") +
    ggplot2::scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), labels = c(`TRUE` = sprintf("%d or more orders", min_n), `FALSE` = sprintf("fewer than %d orders", min_n)), name = NULL) +
    ggplot2::scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.45), guide = "none") +
    ggplot2::facet_grid(panel ~ ., scales = "free_y", switch = "y") +
    ggplot2::scale_x_date(date_breaks = date_breaks, date_labels = "%d %b", expand = c(0.01, 0)) +
    ggplot2::labs(x = "Week starting (Monday)", y = NULL) +
    .trend_theme() + ggplot2::theme(strip.placement = "outside", strip.text.y.left = ggplot2::element_text(angle = 90, hjust = 0.5))
  p
}

## Tendencia POR TURBINA de uma medida ("latency" ou "shutdown"): 1 painel por turbina, mesma escala de y
## (comparavel entre turbinas). Pontos ocos = semanas com menos de min_n ordens atingidas.
plot_response_trend_by_turbine <- function(trend_turbine, measure = c("latency", "shutdown"), threshold = 2,
                                           min_n = 5, ncol = 4, date_breaks = "1 month", show_ci = FALSE) {
  measure <- match.arg(measure)
  d <- data.table::copy(trend_turbine)
  d[, value := get(paste0(measure, "_mean_sec"))]
  d[, n := get(paste0(measure, "_n_reached"))]
  d[, lo := pmax(0, get(paste0(measure, "_ci_low_sec")))][, hi := get(paste0(measure, "_ci_high_sec"))]
  d[, stable := !is.na(n) & n >= min_n]
  ggplot2::ggplot(d[!is.na(value)], ggplot2::aes(x = week_start, y = value)) +
    {if (show_ci) ggplot2::geom_ribbon(data = d[!is.na(lo) & !is.na(hi)], ggplot2::aes(ymin = lo, ymax = hi, group = 1), fill = "#4C72B0", alpha = 0.2, colour = NA)} +
    ggplot2::geom_line(colour = "#4C72B0", linewidth = 0.4) +
    ggplot2::geom_point(ggplot2::aes(shape = stable), colour = "#2B5C8A", size = 1.4, fill = "white") +
    ggplot2::scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), labels = c(`TRUE` = sprintf("%d or more orders", min_n), `FALSE` = sprintf("fewer than %d orders", min_n)), name = NULL) +
    ggplot2::facet_wrap(~ turbine, ncol = ncol) +
    ggplot2::scale_x_date(date_breaks = date_breaks, date_labels = "%b", expand = c(0.02, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::labs(x = "Week starting (Monday)", y = "Seconds") +
    .trend_theme()
}

## % de ordens que atingem o limiar em ate' within_sec: COMBINADO (painel da % semanal com banda de Wilson + painel de ordens)
## e POR TURBINA. Pontos ocos = semanas com menos de min_n ordens avaliadas.
plot_response_within_combined <- function(trend, within_sec = 60, min_n = 30, date_breaks = "2 weeks", show_ci = TRUE) {
  t <- data.table::copy(trend)
  lab_p <- sprintf("Within %d s (%%)", as.integer(within_sec)); lab_n <- "Orders (n)"
  d <- data.table::data.table(week_start = t$week_start, panel = factor(lab_p, levels = c(lab_p, lab_n)), value = t$shutdown_pct_within,
                              lo = t$shutdown_pct_ci_low, hi = t$shutdown_pct_ci_high, n = t$shutdown_n_eligible)
  d[, stable := !is.na(n) & n >= min_n]
  n_d <- data.table::data.table(week_start = t$week_start, panel = factor(lab_n, levels = levels(d$panel)), value = t$n_orders, partial = t$is_partial)
  ggplot2::ggplot(d, ggplot2::aes(x = week_start, y = value)) +
    ggplot2::geom_col(data = n_d, ggplot2::aes(alpha = partial), width = 5, fill = "#9DB4D0") +
    {if (show_ci) ggplot2::geom_ribbon(data = d[!is.na(lo) & !is.na(hi)], ggplot2::aes(ymin = lo, ymax = hi, group = 1), fill = "#4C72B0", alpha = 0.22, colour = NA)} +
    ggplot2::geom_line(data = d[!is.na(value)], colour = "#4C72B0", linewidth = 0.5) +
    ggplot2::geom_point(data = d[!is.na(value)], ggplot2::aes(shape = stable), colour = "#2B5C8A", size = 1.8, fill = "white") +
    ggplot2::scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), labels = c(`TRUE` = sprintf("%d or more orders", min_n), `FALSE` = sprintf("fewer than %d orders", min_n)), name = NULL) +
    ggplot2::scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.45), guide = "none") +
    ggplot2::facet_grid(panel ~ ., scales = "free_y", switch = "y") +
    ggplot2::scale_x_date(date_breaks = date_breaks, date_labels = "%d %b", expand = c(0.01, 0)) +
    ggplot2::labs(x = "Week starting (Monday)", y = NULL) +
    .trend_theme() + ggplot2::theme(strip.placement = "outside", strip.text.y.left = ggplot2::element_text(angle = 90, hjust = 0.5))
}

plot_response_within_by_turbine <- function(trend_turbine, within_sec = 60, min_n = 5, ncol = 4, date_breaks = "1 month", show_ci = FALSE) {
  d <- data.table::copy(trend_turbine)
  d[, `:=`(value = shutdown_pct_within, n = shutdown_n_eligible, lo = shutdown_pct_ci_low, hi = shutdown_pct_ci_high)]
  d[, stable := !is.na(n) & n >= min_n]
  ggplot2::ggplot(d[!is.na(value)], ggplot2::aes(x = week_start, y = value)) +
    {if (show_ci) ggplot2::geom_ribbon(data = d[!is.na(lo) & !is.na(hi)], ggplot2::aes(ymin = lo, ymax = hi, group = 1), fill = "#4C72B0", alpha = 0.2, colour = NA)} +
    ggplot2::geom_line(colour = "#4C72B0", linewidth = 0.4) +
    ggplot2::geom_point(ggplot2::aes(shape = stable), colour = "#2B5C8A", size = 1.4, fill = "white") +
    ggplot2::scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), labels = c(`TRUE` = sprintf("%d or more orders", min_n), `FALSE` = sprintf("fewer than %d orders", min_n)), name = NULL) +
    ggplot2::facet_wrap(~ turbine, ncol = ncol) +
    ggplot2::scale_x_date(date_breaks = date_breaks, date_labels = "%b", expand = c(0.02, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = c(0, 0.04))) +
    ggplot2::labs(x = "Week starting (Monday)", y = sprintf("Orders within %d s (%%)", as.integer(within_sec))) +
    .trend_theme()
}

response_within_legend_combined <- function(threshold = 2, within_sec = 60, min_n = 30, show_ci = TRUE) {
  paste0(sprintf("Weekly percentage of the orders (all turbines) that reached %srpm within %d s of the order start, and number of orders per week (weeks start on Monday). ", threshold, as.integer(within_sec)),
         "Orders that never reached the value count as not within the limit. Lighter bars: partial weeks. Hollow points: weeks with fewer than ", min_n, " orders, unstable percentages.",
         if (show_ci) " Band: 95% Wilson confidence interval of the weekly percentage." else "")
}

response_within_legend_turbine <- function(threshold = 2, within_sec = 60, min_n = 5, show_ci = FALSE) {
  paste0(sprintf("Weekly percentage of the orders that reached %srpm within %d s of the order start, by turbine.", threshold, as.integer(within_sec)),
         " Orders that never reached the value count as not within the limit. Same y scale in all panels. Hollow points: weeks with fewer than ", min_n, " orders. Weeks without orders are not drawn.",
         if (show_ci) " Band: 95% Wilson confidence interval of the weekly percentage." else "")
}

response_within_standalone_text_combined <- function(threshold = 2, within_sec = 60, min_n = 30, show_ci = TRUE) {
  list(title = sprintf("Weekly share of curtailment orders reaching %srpm within %d s (all turbines)", threshold, as.integer(within_sec)),
       notes = paste0("Orders that never reached the value count as not within the limit. Lighter bars: partial weeks. Hollow points: weeks with fewer than ", min_n, " orders, unstable percentages.",
                      if (show_ci) " Band: 95% Wilson confidence interval of the weekly percentage." else ""))
}

response_within_standalone_text_turbine <- function(threshold = 2, within_sec = 60, min_n = 5, show_ci = FALSE) {
  list(title = sprintf("Weekly share of orders reaching %srpm within %d s, by turbine (%%)", threshold, as.integer(within_sec)),
       notes = paste0("Orders that never reached the value count as not within the limit. Same y scale in all panels. Hollow points: weeks with fewer than ", min_n, " orders. Weeks without orders are not drawn.",
                      if (show_ci) " Band: 95% Wilson confidence interval of the weekly percentage." else ""))
}

## Altura sugerida (polegadas) para o grafico por turbina
response_trend_turbine_height <- function(trend_turbine, ncol = 4, per_row = 1.45, base = 1.5) {
  n <- data.table::uniqueN(trend_turbine$turbine)
  base + per_row * ceiling(max(n, 1L) / ncol)
}


## Texto da LEGENDA de cada figura (o titulo e as notas deixam de ir dentro do grafico e passam a legenda,
## escrita pelo relatorio por baixo da figura). Em ingles.
response_trend_legend_combined <- function(threshold = 2, min_n = 30, show_ci = TRUE) {
  paste0("Weekly evolution of the response to curtailments (all turbines): mean latency, mean shutdown time (time to reach ", threshold,
         "rpm) and number of orders per week (weeks start on Monday). Lighter bars: partial weeks. Hollow points: weeks with fewer than ", min_n,
         " orders, unstable means.",
         if (show_ci) " Band: 95% confidence interval of the weekly mean." else "")
}

response_trend_legend_turbine <- function(measure = c("latency", "shutdown"), threshold = 2, min_n = 5, show_ci = FALSE) {
  measure <- match.arg(measure)
  paste0(if (measure == "latency") "Weekly mean latency by turbine (s)." else sprintf("Weekly mean shutdown time (reach %srpm) by turbine (s).", threshold),
         " Same y scale in all panels. Hollow points: weeks with fewer than ", min_n, " orders. Weeks without orders are not drawn.",
         if (show_ci) " Band: 95% confidence interval of the weekly mean." else "")
}


## Versao STANDALONE (autoexplicativa, para partilhar ou colar em apresentacoes): o mesmo grafico com o
## titulo e as notas DENTRO da imagem. A nota vai em 2 linhas (quebra equilibrada entre palavras) e
## alinhada a' esquerda pela margem do desenho (plot.caption.position = "plot"), para nao ser cortada
## no lado direito. Em ingles.

## Parte um texto em 2 linhas de comprimento parecido, so' entre palavras
wrap_two_lines <- function(txt) {
  w <- strsplit(txt, " ", fixed = TRUE)[[1L]]
  if (length(w) < 2L) return(txt)
  len <- cumsum(nchar(w) + 1L)
  total <- len[length(len)]
  cut <- which.min(pmax(len, total - len))           # minimiza a linha mais comprida
  paste(paste(w[seq_len(cut)], collapse = " "), paste(w[-seq_len(cut)], collapse = " "), sep = "\n")
}

response_trend_standalone_text_combined <- function(threshold = 2, min_n = 30, show_ci = TRUE) {
  list(title = "Weekly evolution of the response to curtailments (all turbines)",
       notes = paste0("Lighter bars: partial weeks. Hollow points: weeks with fewer than ", min_n, " orders, unstable means.",
                      if (show_ci) " Band: 95% confidence interval of the weekly mean." else ""))
}

response_trend_standalone_text_turbine <- function(measure = c("latency", "shutdown"), threshold = 2, min_n = 5, show_ci = FALSE) {
  measure <- match.arg(measure)
  list(title = if (measure == "latency") "Weekly mean latency by turbine (s)" else sprintf("Weekly mean shutdown time (reach %srpm) by turbine (s)", threshold),
       notes = paste0("Same y scale in all panels. Hollow points: weeks with fewer than ", min_n, " orders. Weeks without orders are not drawn.",
                      if (show_ci) " Band: 95% confidence interval of the weekly mean." else ""))
}

## p: ggplot sem titulo/nota; txt: list(title, notes)
response_trend_standalone <- function(p, txt) {
  p + ggplot2::labs(title = txt$title, caption = wrap_two_lines(txt$notes)) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 11),
                   plot.title.position = "plot", plot.caption.position = "plot",
                   plot.caption = ggplot2::element_text(hjust = 0, size = 8, lineheight = 1.05, margin = ggplot2::margin(t = 8)))
}
