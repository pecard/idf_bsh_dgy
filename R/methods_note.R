##
## Nota metodologica dos relatorios mensais (BSH/DGY) -- funcoes de apoio
##
## O documento (report/methods_note_template.rmd, lancado por run_methods_note.R) descreve os METODOS dos
## relatorios mensais, que sao fixos entre meses. Os valores numericos citados no texto (limiares, janelas,
## tolerancias) NAO sao escritos a mao: sao lidos dos ficheiros de settings dos relatorios mensais
## (inputs/monthlyReportSettings_<farm>.R) por read_setting_values(), para o texto nunca divergir do que o
## codigo faz. As figuras esquematicas (secção "Figures") sao desenhadas aqui com esses mesmos valores.
##
## Depende de: ggplot2 (figuras). Texto das figuras em ingles (vai para o docx).
##


## 1. Leitura de valores de settings (sem correr o ficheiro inteiro) ----

## Le de `settings_file` os valores de `names`, avaliando SO' as atribuicoes de topo `nome <- <expressao>` cujo lado
## direito e' avaliavel sem depender de outros objetos (constantes, c(...), nomes de turbinas, etc.) -- o ficheiro
## de settings completo faz source de outros ficheiros e le dados, o que nao e' necessario aqui. Nomes nao
## encontrados (ou nao avaliaveis isoladamente) ficam fora da lista devolvida.
read_setting_values <- function(settings_file, names) {
  exprs <- parse(settings_file, keep.source = FALSE)
  env <- new.env(parent = baseenv())
  out <- list()
  for (e in exprs) {
    if (!is.call(e) || !(identical(e[[1L]], as.name("<-")) || identical(e[[1L]], as.name("="))) || !is.name(e[[2L]])) next
    nm <- as.character(e[[2L]])
    if (!nm %in% names) next
    val <- tryCatch(eval(e[[3L]], env), error = function(err) NULL)
    if (!is.null(val)) out[[nm]] <- val
  }
  out
}

## Compara os valores lidos de varios ficheiros de settings (lista nomeada, 1 elemento por parque). Devolve
## list(common = valores iguais em todos os parques, differs = nomes cujo valor difere entre parques).
merge_setting_values <- function(values_by_farm) {
  all_names <- unique(unlist(lapply(values_by_farm, names)))
  common <- list(); differs <- character()
  for (nm in all_names) {
    vals <- lapply(values_by_farm, function(x) x[[nm]])
    if (all(vapply(vals, function(x) identical(x, vals[[1L]]), logical(1)))) common[[nm]] <- vals[[1L]] else differs <- c(differs, nm)
  }
  list(common = common, differs = differs)
}

## Texto de um vetor numerico/caracter para o corpo do documento: "2, 1 and 0"
fmt_list <- function(x, conj = "and") {
  x <- as.character(x)
  if (length(x) <= 1L) return(x)
  paste0(paste(x[-length(x)], collapse = ", "), " ", conj, " ", x[length(x)])
}


## Nomes dos parametros lidos dos settings dos relatorios mensais (ver report/methods_note_template.rmd)
methods_setting_names <- c(
  "proj_timezone", "project_ref", "idf_op_detection_range",
  "heartbeat_interval_min", "heartbeat_offline_gap_min",
  "shorttrack_min_points", "shorttrack_eval_range",
  "safe_shutdown_rpm", "curtailment_start_end_gap_sec", "curtailment_latency_decline_pct", "curtailment_cutin_rpm",
  "shutdown_time_thresholds", "shutdown_time_low_cut", "shutdown_time_high_cut", "shutdown_time_buffer_sec",
  "curtailment_example_n", "curtailment_example_window_before_min", "curtailment_example_window_after_min",
  "response_timeline_unit",
  "safe_dist_rpm_threshold", "safe_dist_speed_trim_q", "safe_dist_reference_line_m", "safe_dist_rotor_radius_m", "safe_dist_already_slowing_rpm",
  "id_transition_late_time_sec", "track_proximity_threshold_m",
  "flight_min_track_points", "flight_speed_ms_min", "flight_speed_ms_max", "riskHeight_lower", "riskHeight_upper",
  "min_individuals_bin_min", "min_individuals_merge_dist_m", "prioritysp"
)

## Monta os valores para o template: le os settings de cada parque, junta os comuns e assinala os que diferem.
## farms: codigos dos parques; settings_dir: pasta dos ficheiros monthlyReportSettings_<farm>.R.
## Devolve list(v, farm_differs, project_refs). Os cortes das bandas de latencia nao estao nos settings: vem do valor
## por omissao de summarise_latency_bands() (R/curtailment_response_latency.R, ja carregado por quem chama).
build_methods_values <- function(farms = c("BSH", "DGY"), settings_dir = "inputs") {
  files <- file.path(settings_dir, sprintf("monthlyReportSettings_%s.R", farms))
  values_by_farm <- setNames(lapply(files, read_setting_values, names = methods_setting_names), farms)
  merged <- merge_setting_values(values_by_farm)

  ## project_ref difere sempre entre parques (nome do parque) -- nao conta como diferenca de parametro
  farm_differs <- setdiff(merged$differs, "project_ref")
  v <- c(merged$common, values_by_farm[[1L]][farm_differs])
  v$latency_cutoffs_sec <- eval(formals(summarise_latency_bands)$cutoffs_sec)

  missing_vals <- setdiff(setdiff(methods_setting_names, "project_ref"), names(v))
  if (length(missing_vals) > 0L) stop("Parametros nao encontrados nos settings: ", paste(missing_vals, collapse = ", "))

  project_refs <- paste(vapply(farms, function(f) sprintf("%s (%s)", values_by_farm[[f]]$project_ref, f), ""), collapse = " and ")
  list(v = v, farm_differs = farm_differs, project_refs = project_refs)
}


## 2. Figuras esquematicas ----
##
## Todas usam dados SINTETICOS, so' para ilustrar o criterio de cada metrica -- nao representam nenhum evento real.

.methods_theme <- function() {
  ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), plot.title = ggplot2::element_text(face = "bold", size = 10),
                   legend.position = "bottom", legend.title = ggplot2::element_blank())
}

.col_ok <- "#2E7D32"; .col_bad <- "#C62828"; .col_ref <- "#1565C0"; .col_neu <- "#546E7A"; .col_amb <- "#EF6C00"


## Heartbeats e tempo offline: o intervalo entre 2 heartbeats consecutivos >= offline_gap_min gera um periodo
## offline que so' comeca online_grace_min (= heartbeat_interval_min) depois do ultimo heartbeat.
methods_fig_availability <- function(v) {
  iv <- v$heartbeat_interval_min; gap_min <- v$heartbeat_offline_gap_min
  hb <- c(0, iv, 2 * iv, 2 * iv + 6 * iv, 2 * iv + 7 * iv, 2 * iv + 8 * iv)       # intervalo grande entre o 3.o e o 4.o heartbeat
  last_before <- hb[3]; next_after <- hb[4]
  seg <- data.frame(
    xmin = c(hb[1], last_before, last_before + iv), xmax = c(last_before, last_before + iv, next_after),
    what = factor(c("Online (heartbeats received)", "Online (first interval after the last heartbeat)", "Offline interval"),
                  levels = c("Online (heartbeats received)", "Online (first interval after the last heartbeat)", "Offline interval")))
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = seg, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1, fill = what), alpha = 0.75) +
    ggplot2::geom_point(data = data.frame(x = hb), ggplot2::aes(x, 0.5), size = 2.6, shape = 21, fill = "white", colour = "black") +
    ggplot2::annotate("segment", x = last_before, xend = next_after, y = 1.18, yend = 1.18, arrow = ggplot2::arrow(ends = "both", length = ggplot2::unit(0.12, "cm"))) +
    ggplot2::annotate("text", x = (last_before + next_after) / 2, y = 1.32, label = sprintf("gap between consecutive heartbeats >= %s min", gap_min), size = 3.2) +
    ggplot2::scale_fill_manual(values = c("#A5D6A7", "#FFE082", "#EF9A9A")) +
    ggplot2::scale_x_continuous(breaks = hb, labels = paste0("t+", hb, " min"), expand = ggplot2::expansion(mult = 0.03)) +
    ggplot2::scale_y_continuous(limits = c(0, 1.5)) +
    ggplot2::labs(x = NULL, y = NULL, title = "Offline interval derived from heartbeats (schematic)") +
    .methods_theme() + ggplot2::theme(axis.text.y = ggplot2::element_blank(), panel.grid = ggplot2::element_blank())
}


## Perfil de RPM de um curtailment: baseline no start, 1.a leitura com queda >= X% (latencia), tempo ate cada limiar.
methods_fig_response <- function(v) {
  t <- seq(-30, 150, by = 2)
  rpm0 <- 12
  rpm <- ifelse(t < 25, rpm0, pmax(0, rpm0 - (t - 25) * 0.17))   # queda linear apos o inicio da resposta (so' esquematico)
  d <- data.frame(t = t, rpm = rpm)
  thr <- sort(v$shutdown_time_thresholds, decreasing = TRUE)
  decl_rpm <- rpm0 * (1 - v$curtailment_latency_decline_pct)
  t_decl <- 25 + (rpm0 - decl_rpm) / 0.17
  t_thr <- 25 + (rpm0 - thr) / 0.17
  end_order <- 100
  p <- ggplot2::ggplot(d, ggplot2::aes(t, rpm)) +
    ggplot2::annotate("rect", xmin = 0, xmax = end_order + v$shutdown_time_buffer_sec, ymin = -Inf, ymax = Inf, fill = .col_neu, alpha = 0.07) +
    ggplot2::geom_line(linewidth = 0.9, colour = "black") +
    ggplot2::geom_vline(xintercept = c(0, end_order), colour = .col_ref, linetype = "solid") +
    ggplot2::annotate("text", x = 0, y = rpm0 + 3.4, label = "order start (t = 0)", hjust = 0.5, size = 3, colour = .col_ref) +
    ggplot2::annotate("text", x = end_order, y = rpm0 + 3.4, label = "order end", hjust = 0.5, size = 3, colour = .col_ref) +
    ggplot2::annotate("text", x = end_order + v$shutdown_time_buffer_sec / 2, y = -1.6, label = sprintf("+ %s s search window", v$shutdown_time_buffer_sec), size = 3, colour = .col_neu) +
    ggplot2::geom_hline(yintercept = decl_rpm, linetype = "dashed", colour = .col_amb) +
    ggplot2::annotate("point", x = t_decl, y = decl_rpm, colour = .col_amb, size = 2.6) +
    ggplot2::annotate("text", x = -29, y = decl_rpm - 0.7, hjust = 0, size = 3, colour = .col_amb,
                      label = sprintf("first reading >= %s%% below the start RPM (latency)", v$curtailment_latency_decline_pct * 100)) +
    ggplot2::annotate("segment", x = 0, xend = t_decl, y = rpm0 + 1.1, yend = rpm0 + 1.1, colour = .col_amb, arrow = ggplot2::arrow(length = ggplot2::unit(0.12, "cm"), ends = "both")) +
    ggplot2::annotate("text", x = t_decl / 2, y = rpm0 + 1.6, label = "latency", size = 3, colour = .col_amb) +
    ggplot2::geom_hline(yintercept = thr, linetype = "dotted", colour = .col_bad) +
    ggplot2::annotate("point", x = t_thr, y = thr, colour = .col_bad, size = 2.2) +
    ggplot2::annotate("text", x = end_order + 4, y = thr + 0.35, label = paste0("time to ", thr, " rpm"), hjust = 0, size = 3, colour = .col_bad) +
    ggplot2::geom_hline(yintercept = v$curtailment_cutin_rpm, linetype = "longdash", colour = .col_neu, linewidth = 0.3) +
    ggplot2::annotate("text", x = 148, y = v$curtailment_cutin_rpm + 0.6, label = "cut-in speed", hjust = 1, size = 2.8, colour = .col_neu) +
    ggplot2::scale_y_continuous(limits = c(-2, rpm0 + 4), breaks = seq(0, 12, 2)) +
    ggplot2::labs(x = "Time since the start of the curtailment order (s)", y = "Rotor speed (rpm)", title = "SCADA rotor speed around a curtailment order (schematic)") +
    .methods_theme()
  p
}


## Distancia de seguranca: x2d no 1.o registo, distancia minima segura = tempo ate ao limiar x velocidade do track,
## margem = x2d - distancia minima segura, linha de referencia (outer cylinder IDF) (esquema 1-D ao longo da linha de aproximacao).
methods_fig_safe_distance <- function(v) {
  ref <- v$safe_dist_reference_line_m
  safe <- ref * 0.55
  cases <- data.frame(y = c(2, 1), x2d = c(ref * 0.93, ref * 0.40), lab = c("Case A: x2d > minimum safe distance (margin > 0, status OK)", "Case B: x2d < minimum safe distance (margin <= 0, status Crit)"),
                      col = c(.col_ok, .col_bad))
  ggplot2::ggplot() +
    ggplot2::geom_vline(xintercept = ref, colour = .col_ref, linetype = "dashed") +
    ggplot2::geom_vline(xintercept = safe, colour = .col_bad, linetype = "dotted") +
    ggplot2::geom_segment(data = cases, ggplot2::aes(x = 0, xend = x2d, y = y, yend = y), colour = "grey70", linewidth = 0.4) +
    ggplot2::geom_segment(data = cases, ggplot2::aes(x = pmin(x2d, safe), xend = pmax(x2d, safe), y = y + 0.18, yend = y + 0.18, colour = col),
                          arrow = ggplot2::arrow(ends = "both", length = ggplot2::unit(0.12, "cm")), show.legend = FALSE) +
    ggplot2::geom_point(data = cases, ggplot2::aes(x2d, y), shape = 21, fill = "white", size = 3.4) +
    ggplot2::geom_point(data = data.frame(x = rep(0, 2), y = c(2, 1)), ggplot2::aes(x, y), shape = 17, size = 4, colour = .col_neu) +
    ggplot2::geom_text(data = cases, ggplot2::aes(x = 0, y = y + 0.38, label = lab), hjust = 0, size = 3) +
    ggplot2::geom_text(data = cases, ggplot2::aes(x = x2d, y = y - 0.22, label = "bird at the first record (x2d)"), size = 2.8) +
    ggplot2::annotate("text", x = safe, y = 0.35, label = sprintf("minimum safe distance = time to %s rpm\nx track speed + rotor radius", v$safe_dist_rpm_threshold), colour = .col_bad, size = 3) +
    ggplot2::annotate("text", x = ref, y = 0.35, label = sprintf("reference line\n(%s m)", ref), colour = .col_ref, size = 3, hjust = 0.5) +
    ggplot2::annotate("text", x = 0, y = 0.35, label = "turbine", colour = .col_neu, size = 3) +
    ggplot2::scale_x_continuous(limits = c(-30, ref * 1.12)) + ggplot2::scale_y_continuous(limits = c(0.1, 2.7)) +
    ggplot2::scale_colour_identity() +
    ggplot2::labs(x = "Horizontal distance from the turbine along the approach line (m)", y = NULL, title = "Safe-distance criterion (schematic)") +
    .methods_theme() + ggplot2::theme(axis.text.y = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank())
}


## Short-track: pontos do track dentro do raio de avaliacao, track curto (< min_points) vs longo.
methods_fig_short_track <- function(v) {
  r <- v$shorttrack_eval_range; n <- v$shorttrack_min_points
  circ <- data.frame(x = r * cos(seq(0, 2 * pi, length.out = 200)), y = r * sin(seq(0, 2 * pi, length.out = 200)))
  short <- data.frame(x = seq(-r * 0.55, -r * 0.55 + (n - 2) * 22, length.out = n - 1), y = seq(r * 0.45, r * 0.30, length.out = n - 1), trk = "Short track")
  long  <- data.frame(x = seq(-r * 1.9, r * 0.2, length.out = 18), y = seq(-r * 0.9, -r * 0.25, length.out = 18), trk = "Long track")
  d <- rbind(short, long)
  ggplot2::ggplot() +
    ggplot2::geom_path(data = circ, ggplot2::aes(x, y), colour = .col_ref, linetype = "dashed") +
    ggplot2::geom_path(data = d, ggplot2::aes(x, y, colour = trk), linewidth = 0.4) +
    ggplot2::geom_point(data = d, ggplot2::aes(x, y, colour = trk), size = 1.8) +
    ggplot2::geom_point(data = data.frame(x = 0, y = 0), ggplot2::aes(x, y), shape = 17, size = 4, colour = .col_neu) +
    ggplot2::annotate("text", x = r * 0.25, y = r * 1.08, label = sprintf("evaluation range (%s m)", r), colour = .col_ref, size = 3) +
    ggplot2::annotate("text", x = -r * 0.55, y = r * 0.62, label = sprintf("fewer than %s points", n), colour = .col_bad, size = 3, hjust = 0) +
    ggplot2::scale_colour_manual(values = c("Short track" = .col_bad, "Long track" = .col_neu)) +
    ggplot2::coord_equal(xlim = c(-r * 2, r * 1.3), ylim = c(-r * 1.1, r * 1.25)) +
    ggplot2::labs(x = "Horizontal distance (m)", y = NULL, title = "Short-track curtailment (schematic, plan view)") +
    .methods_theme()
}


## Transicoes de especie: linha temporal de um track com a classificacao a mudar, o inicio do curtailment e o limiar de atraso.
methods_fig_id_transition <- function(v) {
  late <- v$id_transition_late_time_sec
  d <- data.frame(t = seq(0, 120, by = 10),
                  cls = c(rep("Non-priority", 4), rep("Priority", 9)))
  start_curt <- 80; first_pri <- 40
  ggplot2::ggplot(d, ggplot2::aes(t, 1, fill = cls)) +
    ggplot2::geom_tile(height = 0.4, colour = "white", width = 10) +
    ggplot2::scale_fill_manual(values = c("Non-priority" = "#B0BEC5", "Priority" = "#EF9A9A")) +
    ggplot2::geom_vline(xintercept = start_curt, colour = .col_ref) +
    ggplot2::annotate("text", x = start_curt, y = 1.45, label = "curtailment start", colour = .col_ref, size = 3, hjust = -0.05) +
    ggplot2::geom_vline(xintercept = first_pri, colour = .col_bad, linetype = "dashed") +
    ggplot2::annotate("text", x = first_pri, y = 1.45, label = "first record classified\nas priority", colour = .col_bad, size = 3, hjust = 1.05) +
    ggplot2::annotate("segment", x = first_pri, xend = start_curt, y = 0.62, yend = 0.62, arrow = ggplot2::arrow(ends = "both", length = ggplot2::unit(0.12, "cm"))) +
    ggplot2::annotate("text", x = (first_pri + start_curt) / 2, y = 0.5, label = sprintf("gap > %s s: late by time", late), size = 3) +
    ggplot2::scale_y_continuous(limits = c(0.4, 1.7)) +
    ggplot2::labs(x = "Time along the track (s)", y = NULL, title = "Species classification along a track (schematic: non-priority to priority)") +
    .methods_theme() + ggplot2::theme(axis.text.y = ggplot2::element_blank(), panel.grid = ggplot2::element_blank())
}


## Altura de voo: zona de risco (rotor) entre riskHeight_lower e riskHeight_upper.
methods_fig_risk_height <- function(v) {
  lo <- v$riskHeight_lower; hi <- v$riskHeight_upper
  d <- data.frame(x = c(-300, -220, -140, -60, 20, 100, 180, 260), h = c(330, 290, 240, 190, 150, 120, 150, 210))
  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = lo, ymax = hi, fill = .col_bad, alpha = 0.12) +
    ggplot2::annotate("text", x = -330, y = (lo + hi) / 2, label = sprintf("rotor-swept risk zone\n%s-%s m above ground", lo, hi), hjust = 0, colour = .col_bad, size = 3) +
    ggplot2::annotate("segment", x = 0, xend = 0, y = 0, yend = (lo + hi) / 2, linewidth = 1.3, colour = .col_neu) +
    ggplot2::geom_path(data = d, ggplot2::aes(x, h), colour = "black", linewidth = 0.5) +
    ggplot2::geom_point(data = d, ggplot2::aes(x, h), size = 1.8, shape = 21, fill = ifelse(d$h >= lo & d$h <= hi, .col_bad, "white")) +
    ggplot2::labs(x = "Distance along the flight path (m)", y = "Height above ground (m)", title = "Flight height records and the risk zone (schematic)") +
    .methods_theme()
}


## Numero minimo de individuos: tracks no mesmo bin a menos de merge_dist_m contam como 1 individuo.
methods_fig_min_individuals <- function(v) {
  m <- v$min_individuals_merge_dist_m
  pts <- data.frame(
    x = c(0, 40, 90, 140, 40, 90, 150, 650, 700, 760),
    y = c(0, 25, 40, 55, -40, -45, -35, 20, 45, 70),
    trk = c(rep("Track A", 4), rep("Track B", 3), rep("Track C", 3)))
  ggplot2::ggplot(pts, ggplot2::aes(x, y, colour = trk)) +
    ggplot2::geom_path(linewidth = 0.4) + ggplot2::geom_point(size = 2) +
    ggplot2::annotate("segment", x = 140, xend = 140, y = 55, yend = -35, colour = "black", linetype = "dotted") +
    ggplot2::annotate("text", x = 150, y = 10, label = sprintf("closest approach < %s m:\nA and B = 1 individual", m), hjust = 0, size = 3) +
    ggplot2::annotate("text", x = 705, y = 100, label = "C is far from A and B:\nsecond individual", hjust = 0.5, size = 3) +
    ggplot2::scale_colour_manual(values = c("Track A" = .col_ok, "Track B" = .col_ref, "Track C" = .col_amb)) +
    ggplot2::coord_equal(xlim = c(-60, 900), ylim = c(-120, 130)) +
    ggplot2::labs(x = "Easting (m)", y = "Northing (m)", title = sprintf("Records within one %s-minute bin: 3 tracks, 2 individuals (schematic)", v$min_individuals_bin_min)) +
    .methods_theme()
}


## Constroi todas as figuras de uma vez (lista nomeada), para passar ao template como parametro.
build_methods_figures <- function(v) {
  list(
    availability = methods_fig_availability(v),
    response = methods_fig_response(v),
    safe_distance = methods_fig_safe_distance(v),
    short_track = methods_fig_short_track(v),
    id_transition = methods_fig_id_transition(v),
    risk_height = methods_fig_risk_height(v),
    min_individuals = methods_fig_min_individuals(v)
  )
}
