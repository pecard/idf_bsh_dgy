##
## Evolucao SEMANAL da distancia de ativacao, da duracao e da margem de seguranca dos curtailments de especies prioritarias
## (BSH e DGY na mesma figura)
##
## Pergunta: com uma resposta mais rapida das turbinas ha' a hipotese de a ativacao do curtailment ser adiada (menor
## distancia da ave a' turbina) e de a ordem ser mais curta. Tres figuras semanais, so' para especies prioritarias:
##   1. distancia de ativacao (m): distancia da ave a' turbina no 1.o registo do track que originou a ordem;
##   2. duracao do curtailment (s): end - start da ordem;
##   3. margem de seguranca (m) e % de ordens criticas: margem = distancia de ativacao - distancia minima de seguranca
##      (tempo ate' ao limiar de rpm x velocidade media do track; metodologia KNE, R/curtailment_safe_distance.R).
##
## COMO CORRER: editar inputs/activationTrendSettings.R (parques, periodo, releitura) e dar Source a ESTE ficheiro
## (source("run_activation_trend.R")). Sao so' 2 ficheiros: este e o settings.
##
## Saida: outputs/<AAAAMMDD_HHMM>_<tag>/ com as figuras (PNG, normais e standalone), o xlsx (em ingles), o settings usado, um
## run_info e o relatorio Word. Le curtailments, SCADA e tracks da cache em disco (cache/<parque>/) por omissao;
## force_reread_* <- TRUE relêem esse dataset dos ficheiros brutos e regravam a cache.
##
## Sem R com os dados reais no sandbox onde foi escrito: as funcoes de agregacao e graficos estao testadas com dados
## sinteticos (tests/test_curtailment_activation_trend.R).
##

packages <- c('purrr', 'tidyverse', 'lubridate', 'ggplot2', 'scales', 'janitor', 'readxl', 'writexl',
              'flextable', 'rmarkdown', 'data.table', 'fst', 'rstudioapi')
for (p in packages) {
  if (!require(p, character.only = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}

tryCatch({
  active_doc_path <- rstudioapi::getActiveDocumentContext()$path
  if (isTRUE(nzchar(active_doc_path))) setwd(dirname(active_doc_path))
}, error = function(e) message("Aviso: a usar a working directory atual: ", getwd()))
folder_input <- "inputs"
if (!dir.exists(folder_input) || !dir.exists("R")) {
  stop("Working directory nao esta na raiz do projeto (esperava 'inputs' e 'R' em ", getwd(), "). Usa setwd() e da' Source.")
}

source("R/write_utils.R")
source("R/read_utils.R")
source("R/read_curtailments.R")
source("R/read_scada.R")
source("R/read_tracks.R")
source("R/data_cache.R")
source("R/monthly_report_utils.R")
source("R/curtailment_response.R")
source("R/curtailment_shutdown_time.R")
source("R/curtailment_safe_distance.R")
source("R/curtailment_response_trend.R")
source("R/curtailment_activation_trend.R")
source("R/methodology_notes.R")
source("R/output_paths.R")
source("R/report.R")

if (!exists("generate_report")) generate_report <- TRUE

get_code_version <- function() {
  run_git <- function(args) tryCatch(system2("git", args, stdout = TRUE, stderr = FALSE), error = function(e) character(0))
  hash <- run_git(c("log", "-1", "--format=%h"))
  if (length(hash) == 0L || !nzchar(hash[1])) return("unknown (not a git checkout, or git unavailable)")
  commit_date <- run_git(c("log", "-1", "--format=%ci"))
  dirty <- length(run_git(c("status", "--porcelain"))) > 0L
  out <- if (length(commit_date) > 0L && nzchar(commit_date[1])) sprintf("%s (%s)", hash[1], commit_date[1]) else hash[1]
  if (dirty) paste0(out, " + uncommitted local changes") else out
}
code_version <- get_code_version()


##
## 1. Settings: literais desta analise ----
##

activation_settings_path <- file.path(folder_input, "activationTrendSettings.R")
source(activation_settings_path)
if (length(activation_farms) < 1L) stop("activation_farms vazio em ", activation_settings_path)
message(sprintf("Parques %s -- releitura dos brutos: curtailments = %s, SCADA = %s, tracks = %s (FALSE = cache em disco).",
                paste(activation_farms, collapse = ", "), force_reread_curtailments, force_reread_scada, force_reread_tracks))


##
## 2. Dados e calculos por parque ----
##
## O settings mensal de cada parque e' carregado num ambiente PROPRIO (sys.source), para os dois parques nao
## partilharem variaveis (pastas, padroes, fuso, especies prioritarias, ...). Os mesmos valores dos relatorios mensais.

load_farm_context <- function(farm) {
  env <- new.env(parent = globalenv())
  env$report_month <- format(as.Date(activation_ini_date), "%Y-%m")     # so' para o settings mensal carregar
  settings_file <- file.path(folder_input, sprintf("monthlyReportSettings_%s.R", farm))
  if (!file.exists(settings_file)) stop("Settings do parque nao encontrado: ", settings_file)
  sys.source(settings_file, envir = env)
  env$settings_file <- settings_file
  env
}

farm_orders <- function(farm) {
  cx <- load_farm_context(farm)
  tz <- cx$proj_timezone
  ini <- as.POSIXct(paste(activation_ini_date, "00:00:00"), tz = tz)
  end <- as.POSIXct(paste(activation_end_date, "23:59:59"), tz = tz)
  if (is.na(ini) || is.na(end) || end <= ini) stop("activation_ini_date / activation_end_date invalidos: ", activation_ini_date, " / ", activation_end_date)
  dirs <- unique(c(cx$databases_dir, if (exists("databases_dir_alt", envir = cx)) cx$databases_dir_alt))
  fpat <- if (exists("farm_pattern", envir = cx)) cx$farm_pattern else NULL
  folder_cache <- file.path("cache", cx$farm_code)
  message(sprintf("== %s (%s) ==", farm, cx$farm_code))

  curtl_unfilt <- load_or_read_cache(file.path(folder_cache, "curtl_dt_unfilt.fst"),
    function() read_curtailments_data(dirs, cx$curtailments_pattern, tz = tz, farm_pattern = fpat), force_reread = force_reread_curtailments, tz = tz)
  scada_unfilt <- load_or_read_cache(file.path(folder_cache, "scada_dt_unfilt.fst"),
    function() read_scada_data(dirs, cx$scada_pattern, tz = tz, farm_pattern = fpat), force_reread = force_reread_scada, tz = tz)
  track_unfilt <- load_or_read_cache(file.path(folder_cache, "track_dt_unfilt.fst"),
    function() read_tracks_data(dirs, cx$trackreport_pattern, tz = tz, farm_pattern = fpat), force_reread = force_reread_tracks, tz = tz)

  ## filter_ini/filter_end (nao ini/end bare dentro de DT[...]): curtl_dt_unfilt TEM uma coluna "end"
  filter_ini <- max(ini, cx$scada_ini); filter_end <- min(end, cx$scada_end)
  scada_dt <- as.data.table(scada_unfilt)
  turbinas <- resolve_turbinas_scada(cx$turbinas_scada, scada_dt)
  curtl_all <- as.data.table(curtl_unfilt)[turbine %in% turbinas & start >= filter_ini & start <= filter_end]
  curtl_prio <- curtl_all[species %in% cx$prioritysp]
  message(sprintf("%s: %d ordens no periodo (%d turbinas com SCADA), %d de especies prioritarias.", farm, nrow(curtl_all), length(turbinas), nrow(curtl_prio)))
  if (nrow(curtl_prio) == 0L) warning(farm, ": sem ordens de especies prioritarias no periodo -- confirmar os dados (cache) e o periodo.", call. = FALSE)

  ## so' os tracks das ordens em analise (poupa memoria: o dataset de tracks e' o maior)
  track_dt <- as.data.table(track_unfilt)[track_id %in% curtl_prio$track_id]
  o <- build_activation_orders(curtl_prio, scada_dt, track_dt, farm, tz,
                               start_end_gap_sec = cx$curtailment_start_end_gap_sec, rpm_threshold = cx$safe_dist_rpm_threshold,
                               speed_trim_q = cx$safe_dist_speed_trim_q, already_slowing_rpm_threshold = cx$safe_dist_already_slowing_rpm)
  message(sprintf("%s: %d ordens com distancia de seguranca calculada (track e SCADA).", farm, nrow(o$safe)))
  ## cobertura de tracks por mes: ordens de especies prioritarias com distancia de seguranca / total (o resto nao tem track ou SCADA)
  mon <- function(x) format(x, "%Y-%m", tz = tz)
  cov_m <- merge(o$duration[, .(orders = .N), by = .(month = mon(start))], o$safe[, .(with_track = .N), by = .(month = mon(start))], by = "month", all.x = TRUE)
  cov_m[is.na(with_track), with_track := 0L]
  cov_m[, pct := round(100 * with_track / orders)]
  low <- cov_m[pct < 80]
  if (nrow(low) > 0L) warning(sprintf("%s: menos de 80%% das ordens de especies prioritarias tem track/SCADA nestes meses (os graficos de distancia e margem ficam vazios ou pobres): %s. Confirmar os ficheiros TrackReport (e SCADA) -- check_response_trend_data.R mostra a cobertura de cada ficheiro.",
                               farm, paste(sprintf("%s %d%% (%d de %d)", low$month, low$pct, low$with_track, low$orders), collapse = "; ")), call. = FALSE)

  fmt <- function(x) if (length(x) == 0L || all(is.na(x))) "-" else format(x, "%Y-%m-%d")
  sources <- data.frame(
    Farm = farm, Dataset = c("Curtailments", "SCADA", "Tracks"),
    `Available: first` = c(fmt(min(curtl_unfilt$start)), fmt(min(scada_unfilt$datetime)), fmt(min(track_unfilt$timestamp))),
    `Available: last` = c(fmt(max(curtl_unfilt$start)), fmt(max(scada_unfilt$datetime)), fmt(max(track_unfilt$timestamp))),
    `Available: rows` = format(c(nrow(curtl_unfilt), nrow(scada_unfilt), nrow(track_unfilt)), big.mark = ","),
    check.names = FALSE, stringsAsFactors = FALSE)
  rm(curtl_unfilt, scada_unfilt, track_unfilt, track_dt, scada_dt); invisible(gc())

  list(farm = farm, farm_code = cx$farm_code, project_ref = cx$project_ref, tz = tz, ini = ini, end = end, settings_file = cx$settings_file,
       n_turbines = length(turbinas), n_orders_all = nrow(curtl_all), prioritysp = cx$prioritysp,
       duration = o$duration, safe = o$safe, sources = sources,
       rpm_threshold = cx$safe_dist_rpm_threshold, gap_sec = cx$curtailment_start_end_gap_sec, speed_q = cx$safe_dist_speed_trim_q)
}

res <- lapply(activation_farms, farm_orders)
names(res) <- activation_farms
farms <- activation_farms
dur_all  <- rbindlist(lapply(res, `[[`, "duration"))
safe_all <- rbindlist(lapply(res, `[[`, "safe"))
tz_plot <- res[[1L]]$tz                    # a grelha semanal usa o fuso do 1.o parque (todos os parques da analise estao na mesma regiao)
if (length(unique(vapply(res, function(r) r$tz, character(1)))) > 1L) warning("Parques com fusos diferentes: a grelha semanal usa ", tz_plot, call. = FALSE)
ini <- res[[1L]]$ini; end <- res[[1L]]$end
farm_code_tag <- paste(vapply(res, `[[`, character(1), "farm_code"), collapse = "-")
project_ref <- paste(unique(vapply(res, `[[`, character(1), "project_ref")), collapse = " and ")


##
## 3. Pasta de saida ----
##

trend_tag <- paste(farm_code_tag, "ACTIVATION", format(ini, "%Y%m%d"), format(end, "%Y%m%d"), sep = "_")
run_stamp <- make_run_stamp()
folder_output <- incident_output_folder("outputs", run_stamp, trend_tag)
dir.create(folder_output, showWarnings = FALSE, recursive = TRUE)
out_file <- function(base, ext) file.path(folder_output, out_name(base, ext, trend_tag, run_stamp))
message(sprintf("Parques %s -- periodo %s a %s -- pasta: %s", paste(farms, collapse = ", "), activation_ini_date, activation_end_date, folder_output))


##
## 4. Agregacao semanal / mensal ----
##

grid <- response_week_grid(ini, end, tz_plot)
w_dist   <- weekly_activation_summary(safe_all, "x2d", grid, farms)
w_dur    <- weekly_activation_summary(dur_all, "duration_sec", grid, farms)
w_margin <- weekly_activation_summary(safe_all, "dist_margin_m", grid, farms)
w_crit   <- weekly_critical_share(safe_all, grid, farms)
o_dist   <- overall_activation_summary(safe_all, "x2d", farms)
o_dur    <- overall_activation_summary(dur_all, "duration_sec", farms)
o_margin <- overall_activation_summary(safe_all, "dist_margin_m", farms)
o_crit   <- safe_all[!is.na(status), .(n = .N, n_crit = sum(status == "Crit"), pct_crit = round(100 * mean(status == "Crit"), 1)), by = farm][data.table(farm = farms), on = "farm"]
monthly  <- monthly_activation_summary(dur_all, safe_all, tz_plot)


##
## 5. Graficos ----
##

fig_w_in <- 18 / 2.54       # largura das figuras: 18 cm
figs <- list(
  distance = list(p = plot_activation_distance(w_dist, activation_min_n, activation_show_band), h = 4.6, legend = activation_legend_distance(activation_min_n, activation_show_band), w = fig_w_in),
  duration = list(p = plot_curtailment_duration(w_dur, activation_min_n, activation_show_band), h = 4.6, legend = activation_legend_duration(activation_min_n, activation_show_band), w = fig_w_in),
  margin   = list(p = plot_safety_margin(w_margin, w_crit, activation_min_n, activation_show_band), h = 6.2, legend = activation_legend_margin(activation_min_n, activation_show_band), w = fig_w_in)
)
for (m in names(figs)) {
  ggsave(out_file(sprintf("activation_trend_%s", m), "png"), figs[[m]]$p, width = 180, height = 25.4 * figs[[m]]$h, units = "mm", dpi = 300, bg = "white")
  # versao STANDALONE (titulo + notas na imagem, notas em 2 linhas) para partilhar ou colar em apresentacoes
  ggsave(out_file(sprintf("activation_trend_%s_standalone", m), "png"),
         response_trend_standalone(figs[[m]]$p, activation_standalone_text(m, activation_min_n, activation_show_band)),
         width = 180, height = 25.4 * figs[[m]]$h + 14, units = "mm", dpi = 300, bg = "white")
}


##
## 6. Exportacao (xlsx em ingles) e registo da corrida ----
##

run_info <- data.table(
  Item = c("Farms", "Analysis period", "Species", "Min. orders per week for a stable value", "Orders in the period, all species (n)", "Orders of priority species (n)",
           "Orders with a safe distance (n)", "RPM threshold of the safe distance (rpm)", "RPM at the start: max. gap before the start (s)", "Flight speed: upper quantile trimmed",
           "Farm settings files", "Time zone", "Code version", "Run"),
  Value = c(paste(farms, collapse = ", "), sprintf("%s to %s", activation_ini_date, activation_end_date), "Priority species (list of the farm settings)", as.character(activation_min_n),
            paste(sprintf("%s: %d", farms, vapply(res, `[[`, integer(1), "n_orders_all")), collapse = "; "),
            paste(sprintf("%s: %d", farms, vapply(res, function(r) nrow(r$duration), integer(1))), collapse = "; "),
            paste(sprintf("%s: %d", farms, vapply(res, function(r) nrow(r$safe), integer(1))), collapse = "; "),
            paste(unique(vapply(res, function(r) as.character(r$rpm_threshold), character(1))), collapse = ", "),
            paste(unique(vapply(res, function(r) as.character(r$gap_sec), character(1))), collapse = ", "),
            paste(unique(vapply(res, function(r) as.character(r$speed_q), character(1))), collapse = ", "),
            paste(vapply(res, function(r) basename(r$settings_file), character(1)), collapse = ", "), tz_plot, code_version, run_stamp))

write_xlsx_local(
  list(
    Weekly_activation_distance = w_dist, Weekly_duration = w_dur, Weekly_safety_margin = w_margin, Weekly_critical_share = w_crit,
    Monthly = monthly,
    Overall_distance = o_dist, Overall_duration = o_dur, Overall_margin = o_margin, Overall_critical = o_crit,
    Orders_duration = dur_all, Orders_safe_distance = safe_all,
    Run_info = run_info
  ),
  out_file("activation_trend", "xlsx")
)

## Settings usados (copia na pasta da corrida) e registo de data/hora/commit
file.copy(activation_settings_path, file.path(folder_output, sprintf("settings_activation_%s_%s.R", trend_tag, run_stamp)), overwrite = TRUE)
for (r in res) file.copy(r$settings_file, file.path(folder_output, sprintf("settings_%s_%s_%s.R", r$farm, trend_tag, run_stamp)), overwrite = TRUE)
writeLines(c(sprintf("Run: %s", run_stamp), sprintf("Farms: %s", paste(farms, collapse = ", ")), sprintf("Period: %s to %s", activation_ini_date, activation_end_date),
             sprintf("Code version: %s", code_version)), file.path(folder_output, sprintf("run_info_%s_%s.txt", trend_tag, run_stamp)))


##
## 7. Relatorio Word ----
##

report_params <- list(
  title = sprintf("Activation Distance, Duration and Safety Margin of Curtailments - %s", project_ref),
  project_ref = project_ref, farms = farms,
  period_start = activation_ini_date, period_end = activation_end_date,
  analysis_date = format(Sys.time(), "%Y-%m-%d"), username = activation_team, code_version = code_version,
  timezone_name = tz_plot, min_n = activation_min_n, show_band = activation_show_band,
  species_text = paste(sort(unique(unlist(lapply(res, `[[`, "prioritysp")))), collapse = ", "),
  figs = figs, overall = list(distance = o_dist, duration = o_dur, margin = o_margin, critical = o_crit),
  monthly = as.data.frame(monthly),
  orders_table = data.frame(Farm = farms, `Turbines with SCADA (n)` = vapply(res, `[[`, integer(1), "n_turbines"),
                            `Orders, all species (n)` = vapply(res, `[[`, integer(1), "n_orders_all"),
                            `Orders, priority species (n)` = vapply(res, function(r) nrow(r$duration), integer(1)),
                            `With a safe distance (n)` = vapply(res, function(r) nrow(r$safe), integer(1)), check.names = FALSE),
  data_sources = do.call(rbind, lapply(res, `[[`, "sources")),
  rpm_threshold = res[[1L]]$rpm_threshold, start_end_gap_sec = res[[1L]]$gap_sec, speed_q = res[[1L]]$speed_q,
  xlsx_name = out_name("activation_trend", "xlsx", trend_tag, run_stamp)
)

if (isTRUE(generate_report)) {
  build_idf_report(
    output_file    = out_file("Activation_Trend_Report", "docx"),
    report_params  = report_params,
    template       = "report/activation_trend_report_template.rmd",
    reference_docx = file.path(folder_input, "Mod.001.05_template_documentos_gerais.docx")
  )
} else {
  message("generate_report = FALSE -- .docx NAO gerado (tabelas no ambiente e no xlsx em ", folder_output, ").")
}
message("Concluido: ", folder_output)
