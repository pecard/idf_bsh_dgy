##
## Evolucao SEMANAL da distancia de ativacao, da duracao e da margem de seguranca dos curtailments
## de especies prioritarias -- varios parques na MESMA figura (cor = parque)
##
## Pergunta: com uma resposta mais rapida das turbinas (menor tempo ate' parar), a ativacao do curtailment pode ser
## adiada (menor distancia da ave a' turbina) e a ordem pode ser mais curta. Tres medidas, por semana (segunda a
## domingo, fuso do parque), so' para as ordens de especies prioritarias:
##   1. distancia de ativacao (m): distancia horizontal da ave a' turbina no 1.o registo do track que originou a ordem
##      (x2d de compute_safe_distance(), aproximacao ao momento do disparo);
##   2. duracao do curtailment (s): end - start da ordem;
##   3. margem de seguranca (m): x2d - distancia minima de seguranca (tempo ate' ao limiar de rpm x velocidade media do
##      track), e % de ordens "Crit" (margem <= 0, a ave podia chegar ao rotor antes de a turbina atingir o limiar).
## Cada semana mostra a mediana e o intervalo interquartil (distribuicoes assimetricas) e o n.o de ordens; pontos ocos =
## semanas com menos de min_n ordens.
##
## Depende de: data.table, ggplot2, R/curtailment_response_trend.R (response_week_start/grid, .wilson_pct, .trend_theme,
## response_trend_standalone), R/curtailment_safe_distance.R (compute_safe_distance)
##

## Tabela por ordem (parque, turbina, track, especie, start, end, duracao, e -- quando ha' track e SCADA -- x2d, margem, estado)
## curtl_dt: ordens de especies prioritarias (turbine, track_id, species, start, end); scada_dt; track_dt (track_id, dist,
## speed_ms). Devolve duas tabelas: duration (TODAS as ordens) e safe (as que tem track/SCADA para a distancia de seguranca).
build_activation_orders <- function(curtl_dt, scada_dt, track_dt, farm, tz,
                                    start_end_gap_sec = 2, rpm_threshold = 2, speed_trim_q = 0.95,
                                    already_slowing_rpm_threshold = 6) {
  cu <- data.table::as.data.table(curtl_dt)
  dur <- cu[, .(farm = rep(farm, .N), turbine, track_id, species, start, end,
                duration_sec = as.numeric(difftime(end, start, units = "secs")),
                week_start = response_week_start(start, tz))]
  safe_cols <- c("farm", "turbine", "track_id", "species", "start", "x2d", "time_to_threshold_sec", "avg_speed_ms",
                 "min_safe_dist_m", "dist_margin_m", "status", "turbine_state", "week_start")
  empty_safe <- data.table::data.table(farm = character(), turbine = character(), track_id = character(), species = character(),
                                       start = as.POSIXct(character()), x2d = numeric(), time_to_threshold_sec = numeric(),
                                       avg_speed_ms = numeric(), min_safe_dist_m = numeric(), dist_margin_m = numeric(),
                                       status = character(), turbine_state = character(), week_start = as.Date(character()))
  if (nrow(cu) == 0L || nrow(track_dt) == 0L || nrow(scada_dt) == 0L) return(list(duration = dur, safe = empty_safe))
  sd <- compute_safe_distance(cu, scada_dt, track_dt, start_end_gap_sec = start_end_gap_sec, rpm_threshold = rpm_threshold,
                              speed_trim_q = speed_trim_q, already_slowing_rpm_threshold = already_slowing_rpm_threshold)
  sd[, `:=`(farm = farm, week_start = response_week_start(start, tz))]
  list(duration = dur, safe = sd[!is.na(x2d), ..safe_cols])
}

## Mediana e quartis semanais de uma coluna numerica, por parque (e semana). Semanas sem ordens: n = 0 e NA.
## grid: response_week_grid(); farms: parques a incluir (todos aparecem em todas as semanas).
weekly_activation_summary <- function(dt, value_col, grid, farms) {
  full <- data.table::CJ(farm = farms, week_start = grid$week_start, sorted = FALSE)
  x <- data.table::as.data.table(dt)
  s <- if (nrow(x) == 0L) data.table::data.table(farm = character(), week_start = as.Date(character()), n = integer(),
                                                   median = numeric(), q25 = numeric(), q75 = numeric(), mean = numeric()) else
    x[!is.na(get(value_col)), .(n = .N, median = round(stats::median(get(value_col)), 1),
                                q25 = round(as.numeric(stats::quantile(get(value_col), 0.25)), 1),
                                q75 = round(as.numeric(stats::quantile(get(value_col), 0.75)), 1),
                                mean = round(mean(get(value_col)), 1)), by = .(farm, week_start)]
  out <- merge(full, s, by = c("farm", "week_start"), all.x = TRUE)
  out[is.na(n), n := 0L]
  out <- merge(out, grid[, .(week_start, is_partial)], by = "week_start", all.x = TRUE)
  data.table::setorder(out, farm, week_start)
  out[]
}

## % semanal de ordens "Crit" (margem <= 0) por parque, com intervalo de Wilson de 95%
weekly_critical_share <- function(safe_dt, grid, farms) {
  full <- data.table::CJ(farm = farms, week_start = grid$week_start, sorted = FALSE)
  x <- data.table::as.data.table(safe_dt)[!is.na(status)]
  s <- if (nrow(x) == 0L) data.table::data.table(farm = character(), week_start = as.Date(character()), n = integer(), n_crit = integer(),
                                                   pct_crit = numeric(), ci_low = numeric(), ci_high = numeric()) else
    x[, {
      k <- sum(status == "Crit"); ci <- .wilson_pct(k, .N)
      list(n = .N, n_crit = k, pct_crit = round(100 * k / .N, 1), ci_low = ci[1L], ci_high = ci[2L])
    }, by = .(farm, week_start)]
  out <- merge(full, s, by = c("farm", "week_start"), all.x = TRUE)
  out[is.na(n), `:=`(n = 0L, n_crit = 0L)]
  out <- merge(out, grid[, .(week_start, is_partial)], by = "week_start", all.x = TRUE)
  data.table::setorder(out, farm, week_start)
  out[]
}

## Resumo do periodo todo por parque (n, mediana, quartis) -- para a tabela do relatorio
overall_activation_summary <- function(dt, value_col, farms) {
  x <- data.table::as.data.table(dt)[!is.na(get(value_col))]
  out <- data.table::data.table(farm = farms)
  s <- if (nrow(x) == 0L) NULL else x[, .(n = .N, median = round(stats::median(get(value_col)), 1),
                                         q25 = round(as.numeric(stats::quantile(get(value_col), 0.25)), 1),
                                         q75 = round(as.numeric(stats::quantile(get(value_col), 0.75)), 1)), by = farm]
  out <- if (is.null(s)) out[, `:=`(n = 0L, median = NA_real_, q25 = NA_real_, q75 = NA_real_)] else merge(out, s, by = "farm", all.x = TRUE)
  out[is.na(n), n := 0L]
  out[]
}

.farm_colours <- function(farms) {
  pal <- c("#4C72B0", "#DD8452", "#55A868", "#C44E52")
  stats::setNames(pal[seq_along(farms)], farms)
}

## Grafico generico: painel(is) de uma medida (mediana + banda) + painel de n.o de ordens por semana, 1 cor por parque.
##   panels: lista de data.tables (week_start, farm, value, lo, hi, n) com o nome = rotulo do painel (eixo y)
##   n_dt: week_start, farm, n, is_partial (painel "Orders (n)")
plot_activation_panels <- function(panels, n_dt, min_n = 10, date_breaks = "2 weeks", show_band = TRUE, y_limits = NULL) {
  farms <- unique(n_dt$farm)
  cols <- .farm_colours(farms)
  lab_n <- "Orders (n)"
  d <- data.table::rbindlist(lapply(names(panels), function(nm) data.table::copy(panels[[nm]])[, panel := nm]))
  d[, stable := !is.na(n) & n >= min_n]
  d[, panel := factor(panel, levels = c(names(panels), lab_n))]
  nn <- data.table::copy(n_dt)[, panel := factor(lab_n, levels = levels(d$panel))]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = week_start, y = value, colour = farm, fill = farm, group = farm)) +
    ggplot2::geom_col(data = nn, ggplot2::aes(y = n, alpha = is_partial), position = ggplot2::position_dodge(width = 4), width = 3.6, colour = NA) +
    {if (show_band) ggplot2::geom_ribbon(data = d[!is.na(lo) & !is.na(hi)], ggplot2::aes(ymin = lo, ymax = hi), alpha = 0.16, colour = NA)} +
    ggplot2::geom_line(data = d[!is.na(value)], linewidth = 0.5) +
    ggplot2::geom_point(data = d[!is.na(value)], ggplot2::aes(shape = stable), size = 1.8, fill = "white") +
    ggplot2::scale_colour_manual(values = cols, name = NULL) + ggplot2::scale_fill_manual(values = cols, name = NULL) +
    ggplot2::scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), labels = c(`TRUE` = sprintf("%d or more orders", min_n), `FALSE` = sprintf("fewer than %d orders", min_n)), name = NULL) +
    ggplot2::scale_alpha_manual(values = c(`FALSE` = 0.85, `TRUE` = 0.4), guide = "none") +
    ggplot2::facet_grid(panel ~ ., scales = "free_y", switch = "y") +
    ggplot2::scale_x_date(date_breaks = date_breaks, date_labels = "%d %b", expand = c(0.01, 0)) +
    ggplot2::labs(x = "Week starting (Monday)", y = NULL) +
    .trend_theme() + ggplot2::theme(strip.placement = "outside", strip.text.y.left = ggplot2::element_text(angle = 90, hjust = 0.5))
  p
}

## Linhas de painel (value/lo/hi) a partir do resumo semanal de weekly_activation_summary()
.panel_median_iqr <- function(w, show_band = TRUE) {
  w[, .(week_start, farm, value = median, lo = if (show_band) q25 else NA_real_, hi = if (show_band) q75 else NA_real_, n = n)]
}

plot_activation_distance <- function(w, min_n = 10, show_band = TRUE) {
  panels <- list(`Activation distance (m)` = .panel_median_iqr(w, show_band))
  plot_activation_panels(panels, w[, .(week_start, farm, n, is_partial)], min_n, show_band = show_band)
}

plot_curtailment_duration <- function(w, min_n = 10, show_band = TRUE) {
  panels <- list(`Duration (s)` = .panel_median_iqr(w, show_band))
  plot_activation_panels(panels, w[, .(week_start, farm, n, is_partial)], min_n, show_band = show_band)
}

## margem: painel da mediana (m) + painel da % de ordens criticas (banda de Wilson)
plot_safety_margin <- function(w_margin, w_crit, min_n = 10, show_band = TRUE) {
  crit <- w_crit[, .(week_start, farm, value = pct_crit, lo = if (show_band) ci_low else NA_real_, hi = if (show_band) ci_high else NA_real_, n = n)]
  panels <- list(`Safety margin (m)` = .panel_median_iqr(w_margin, show_band), `Critical orders (%)` = crit)
  plot_activation_panels(panels, w_margin[, .(week_start, farm, n, is_partial)], min_n, show_band = show_band)
}

## Textos (legenda da figura no relatorio; titulo e notas das versoes standalone). Em ingles.
activation_note_common <- function(min_n, show_band, band_text = "Band: interquartile range of the orders of the week.") {
  paste0("Priority species only. Lighter bars: partial weeks. Hollow points: weeks with fewer than ", min_n, " orders, unstable values.",
         if (show_band) paste0(" ", band_text) else "")
}

activation_legend_distance <- function(min_n = 10, show_band = TRUE) {
  paste0("Weekly activation distance of the curtailment orders: horizontal distance from the bird to the turbine at the first record of the track ",
         "that triggered the order (weekly median), and number of orders per week, by wind farm (weeks start on Monday). ", activation_note_common(min_n, show_band))
}
activation_legend_duration <- function(min_n = 10, show_band = TRUE) {
  paste0("Weekly duration of the curtailment orders (end minus start of the order; weekly median) and number of orders per week, by wind farm ",
         "(weeks start on Monday). ", activation_note_common(min_n, show_band))
}
activation_legend_margin <- function(min_n = 10, show_band = TRUE) {
  paste0("Weekly safety margin (activation distance minus the minimum safe distance; weekly median) and percentage of critical orders (margin of zero ",
         "or less), with the number of orders per week, by wind farm (weeks start on Monday). ",
         activation_note_common(min_n, show_band, "Bands: interquartile range of the margin; 95% Wilson confidence interval of the percentage."))
}
activation_standalone_text <- function(measure = c("distance", "duration", "margin"), min_n = 10, show_band = TRUE) {
  measure <- match.arg(measure)
  list(title = switch(measure,
                      distance = "Weekly activation distance of curtailment orders, priority species",
                      duration = "Weekly duration of curtailment orders, priority species",
                      margin = "Weekly safety margin of curtailment orders, priority species"),
       notes = switch(measure,
                      distance = paste0("Distance from the bird to the turbine at the first record of the triggering track (weekly median). ", activation_note_common(min_n, show_band)),
                      duration = paste0("End minus start of the order (weekly median). ", activation_note_common(min_n, show_band)),
                      margin = paste0("Margin = activation distance minus minimum safe distance; critical = margin of zero or less. ",
                                      activation_note_common(min_n, show_band, "Bands: interquartile range; 95% Wilson interval."))))
}


## Resumo por MES de calendario e parque: n.o de ordens, medianas (distancia de ativacao, duracao, margem) e % de ordens criticas
monthly_activation_summary <- function(dur_dt, safe_dt, tz) {
  mon <- function(x) format(x, "%Y-%m", tz = tz)
  d <- data.table::as.data.table(dur_dt)
  s <- data.table::as.data.table(safe_dt)
  dm <- if (nrow(d) == 0L) data.table::data.table(farm = character(), month = character(), orders = integer(), duration_median_sec = numeric()) else
    d[, .(orders = .N, duration_median_sec = round(stats::median(duration_sec, na.rm = TRUE), 1)), by = .(farm, month = mon(start))]
  sm <- if (nrow(s) == 0L) data.table::data.table(farm = character(), month = character(), orders_with_track = integer(), distance_median_m = numeric(),
                                                    margin_median_m = numeric(), critical_n = integer(), critical_pct = numeric()) else
    s[!is.na(status), .(orders_with_track = .N, distance_median_m = round(stats::median(x2d), 1), margin_median_m = round(stats::median(dist_margin_m), 1),
                        critical_n = sum(status == "Crit"), critical_pct = round(100 * mean(status == "Crit"), 1)), by = .(farm, month = mon(start))]
  out <- merge(dm, sm, by = c("farm", "month"), all = TRUE)
  data.table::setorder(out, month, farm)
  out[]
}
