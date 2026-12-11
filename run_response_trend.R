##
## Evolucao SEMANAL da resposta a curtailments: latencia e tempo ate' atingir um limiar de RPM
##
## Relatorio proprio (template report/response_trend_report_template.rmd), por parque:
##   1. tendencia COMBINADA (todas as turbinas) da media semanal da latencia e do tempo ate' 2 rpm
##      (e 1 e 0 rpm, se trend_thresholds os incluir);
##   2. tendencia POR TURBINA das mesmas medias semanais;
##   + resumo mensal e tabelas por semana e por turbina (o n.o de ordens acompanha sempre cada media).
##
## Reutiliza os calculos por ordem dos relatorios mensais, sem os refazer:
##   time_to_first_decline()   (R/curtailment_response_latency.R) -> latencia
##   time_to_rpm_thresholds()  (R/curtailment_shutdown_time.R)    -> tempo ate' 2 / 1 / 0 rpm
## e agrega-os por semana em R/curtailment_response_trend.R. Parametros de leitura e de calculo:
## os do settings MENSAL do parque (mesmos valores dos relatorios mensais); periodo e limiares:
## inputs/responseTrendSettings.R.
##
## Uso: editar inputs/responseTrendSettings.R (parque BSH/DGY, periodo, limiares, releitura dos brutos) e dar Source a
## ESTE ficheiro (source("run_response_trend.R")). Sao so' 2 ficheiros: este e o settings.
## Cada corrida grava numa pasta propria, outputs/<AAAAMMDD_HHMM>_<parque>_RESPONSE_<ini>_<end>/, com
## todos os ficheiros com o mesmo sufixo, o settings usado e um run_info -- uma corrida anterior nunca
## e' sobrescrita (so' 2 corridas no MESMO minuto partilham a pasta).
## Le so' curtailments e SCADA, da cache em disco (cache/<parque>/) por omissao; force_reread_scada /
## force_reread_curtailments <- TRUE relêem esse dataset dos ficheiros brutos e regravam a cache (partilhada com
## os relatorios mensais e anual do mesmo parque).
##
## Sem R com os dados reais no sandbox onde foi escrito: as funcoes de agregacao e o template estao
## testados com dados sinteticos (tests/test_curtailment_response_trend.R).
##

## Mesma ordem de pacotes do relatorio mensal (IDF_monthly_report.R): tidyverse ANTES de data.table, para o data.table
## ficar com first()/last()/between(). read_curtailments_data() usa verbos do dplyr (mutate, bind_rows, distinct) e %>%
## sem os qualificar -- precisam de estar anexados (tidyverse); sem eles a releitura dos curtailments falha com
## 'could not find function "mutate"'.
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
source("R/data_cache.R")
source("R/monthly_report_utils.R")
source("R/curtailment_response.R")
source("R/curtailment_response_latency.R")
source("R/curtailment_shutdown_time.R")
source("R/curtailment_response_trend.R")
source("R/read_tracks.R")
source("R/curtailment_safe_distance.R")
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

## Progresso: a hora de cada passo (se o script parar, o ultimo "[hh:mm:ss]" mostra onde)
step <- function(txt) message(sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), txt))


##
## 1. Settings: literais desta analise + settings mensal do parque ----
##

source(file.path(folder_input, "responseTrendSettings.R"))
trend_settings_path <- file.path(folder_input, "responseTrendSettings.R")
message(sprintf("Parque %s -- releitura dos brutos: curtailments = %s, SCADA = %s (FALSE = cache em disco).", trend_farm, force_reread_curtailments, force_reread_scada))

## O settings mensal calcula ini/end a partir de report_month: definir o mes inicial so' para o
## carregar; ini/end sao substituidos a seguir pelos literais desta analise
report_month <- format(as.Date(trend_ini_date), "%Y-%m")
source(file.path(folder_input, trend_farm_settings_file))

ini <- as.POSIXct(paste(trend_ini_date, "00:00:00"), tz = proj_timezone)
end <- as.POSIXct(paste(trend_end_date, "23:59:59"), tz = proj_timezone)
if (is.na(ini) || is.na(end) || end <= ini) stop("trend_ini_date / trend_end_date invalidos: ", trend_ini_date, " / ", trend_end_date)

databases_dirs <- unique(c(databases_dir, if (exists("databases_dir_alt")) databases_dir_alt))
folder_cache <- file.path("cache", farm_code)
farm_pattern_arg <- if (exists("farm_pattern")) farm_pattern else NULL

## Protecao: uma releitura sem NENHUM ficheiro encontrado (ex: drive G: nao montada, padrao errado) regravaria a
## cache VAZIA e apagaria os dados em cache. Se um dataset vai ser relido, tem de haver ficheiros.
for (chk in list(list(name = "curtailments", flag = force_reread_curtailments, pattern = curtailments_pattern),
                 list(name = "SCADA", flag = force_reread_scada, pattern = scada_pattern))) {
  if (isTRUE(chk$flag) && length(list_files_multi_dir(databases_dirs, chk$pattern, farm_pattern_arg)) == 0L) {
    stop(sprintf("Releitura de %s pedida, mas nao ha' ficheiros '%s' em %s -- confirmar que a pasta esta' acessivel (drive montada?); a cache NAO foi alterada.",
                 chk$name, chk$pattern, paste(databases_dirs, collapse = "; ")))
  }
}

trend_tag <- paste(farm_code, "RESPONSE", format(ini, "%Y%m%d"), format(end, "%Y%m%d"), sep = "_")
run_stamp <- make_run_stamp()
folder_output <- incident_output_folder("outputs", run_stamp, trend_tag)
dir.create(folder_output, showWarnings = FALSE, recursive = TRUE)
out_file <- function(base, ext) file.path(folder_output, out_name(base, ext, trend_tag, run_stamp))
message(sprintf("Parque %s -- periodo %s a %s -- pasta: %s", farm_code, trend_ini_date, trend_end_date, folder_output))


##
## 2. Dados: curtailments e SCADA (cache em disco do parque) ----
##
## current = NULL: nunca reutilizar objetos em memoria de outro parque/corrida (reuse_or_load_cache()
## nao sabe de que parque sao) -- vai sempre a' cache em disco farm-specific.

curtl_dt_unfilt <- reuse_or_load_cache(
  NULL, "curtl_dt_unfilt", file.path(folder_cache, "curtl_dt_unfilt.fst"),
  function() read_curtailments_data(databases_dirs, curtailments_pattern, tz = proj_timezone, farm_pattern = farm_pattern_arg),
  force_reread = force_reread_curtailments, tz = proj_timezone
)
scada_dt_unfilt <- reuse_or_load_cache(
  NULL, "scada_dt_unfilt", file.path(folder_cache, "scada_dt_unfilt.fst"),
  function() read_scada_data(databases_dirs, scada_pattern, tz = proj_timezone, farm_pattern = farm_pattern_arg),
  force_reread = force_reread_scada, tz = proj_timezone
)

## filter_ini/filter_end (nao ini/end bare dentro de DT[...]): curtl_dt_unfilt TEM uma coluna "end"
filter_ini <- max(ini, scada_ini)        # nao ha' SCADA antes de scada_ini (settings do parque)
filter_end <- min(end, scada_end)
scada_dt <- as.data.table(scada_dt_unfilt)       # SCADA completo (nao filtrado): as janelas de cada ordem sao filtradas pelo join
turbinas_trend <- resolve_turbinas_scada(turbinas_scada, scada_dt)
curtl_scada_dt <- as.data.table(curtl_dt_unfilt)[turbine %in% turbinas_trend & start >= filter_ini & start <= filter_end]
message(sprintf("Curtailments no periodo, em %d turbina(s) com SCADA: %d.", length(turbinas_trend), nrow(curtl_scada_dt)))
if (nrow(curtl_scada_dt) == 0L) stop("Sem curtailments de turbinas com SCADA no periodo ", trend_ini_date, " a ", trend_end_date, " -- confirmar os dados (cache) e o periodo.")


##
## 3. Calculos por ordem (os mesmos dos relatorios mensais) ----
##

step("Calculos por ordem: latencia e tempo ate ao limiar")

latency_dt <- time_to_first_decline(
  curtl_scada_dt, scada_dt, decline_pct_threshold = curtailment_latency_decline_pct,
  start_end_gap_sec = curtailment_start_end_gap_sec, buffer_after_end_sec = shutdown_time_buffer_sec,
  cutin_rpm = curtailment_cutin_rpm
)
tt_dt <- time_to_rpm_thresholds(
  curtl_scada_dt, scada_dt, thresholds = trend_thresholds,
  start_end_gap_sec = curtailment_start_end_gap_sec, buffer_after_end_sec = shutdown_time_buffer_sec,
  cutin_rpm = curtailment_cutin_rpm
)


##
## 4. Agregacao semanal / mensal / por turbina ----
##

step("Agregacao semanal, mensal e por turbina")

by_th <- function(f) stats::setNames(lapply(trend_thresholds, f), as.character(trend_thresholds))
weekly_all      <- by_th(function(th) weekly_response_trend(latency_dt, tt_dt, th, FALSE, ini, end, proj_timezone, within_sec = trend_within_sec))
weekly_turbine  <- by_th(function(th) weekly_response_trend(latency_dt, tt_dt, th, TRUE, ini, end, proj_timezone, within_sec = trend_within_sec))
overall         <- by_th(function(th) overall_response_summary(latency_dt, tt_dt, th, within_sec = trend_within_sec))
turbine_overall <- by_th(function(th) turbine_response_summary(latency_dt, tt_dt, th, within_sec = trend_within_sec))
monthly         <- rbindlist(lapply(trend_thresholds, function(th) monthly_response_summary(latency_dt, tt_dt, th, proj_timezone, within_sec = trend_within_sec)))


##
## 4b. Ativacao e margem de seguranca (especies prioritarias; so' se trend_include_activation) ----
##

step("Ativacao e margem de seguranca (leitura dos tracks e calculo)")
## O settings mensal de cada parque e' carregado num ambiente PROPRIO (sys.source), para os parques nao partilharem
## variaveis (pastas, padroes, fuso, turbinas, ...). Os mesmos valores dos relatorios mensais. Para o parque desta corrida
## reutilizam-se os curtailments e o SCADA ja carregados; os tracks vem da cache em disco (cache/<parque>/track_dt_unfilt.fst).

activation <- NULL
if (isTRUE(trend_include_activation)) {
  act_farms <- if (is.null(trend_activation_farms)) trend_farm else trend_activation_farms
  if (!trend_farm %in% act_farms) stop("trend_activation_farms tem de incluir trend_farm ('", trend_farm, "'): ", paste(act_farms, collapse = ", "))
  if (length(trend_priority_species) == 0L) stop("trend_priority_species vazio em ", trend_settings_path)

  activation_farm_orders <- function(farm, curtl_unfilt = NULL, scada_unfilt = NULL) {
    cx <- new.env(parent = globalenv())
    cx$report_month <- format(as.Date(trend_ini_date), "%Y-%m")             # so' para o settings mensal carregar
    settings_file <- file.path(folder_input, sprintf("monthlyReportSettings_%s.R", farm))
    if (!file.exists(settings_file)) stop("Settings do parque nao encontrado: ", settings_file)
    sys.source(settings_file, envir = cx)
    tz <- cx$proj_timezone
    f_ini <- as.POSIXct(paste(trend_ini_date, "00:00:00"), tz = tz); f_end <- as.POSIXct(paste(trend_end_date, "23:59:59"), tz = tz)
    dirs <- unique(c(cx$databases_dir, if (exists("databases_dir_alt", envir = cx)) cx$databases_dir_alt))
    fpat <- if (exists("farm_pattern", envir = cx)) cx$farm_pattern else NULL
    cache_dir <- file.path("cache", cx$farm_code)
    message(sprintf("== Ativacao: %s (%s) ==", farm, cx$farm_code))
    if (is.null(curtl_unfilt)) curtl_unfilt <- load_or_read_cache(file.path(cache_dir, "curtl_dt_unfilt.fst"),
      function() read_curtailments_data(dirs, cx$curtailments_pattern, tz = tz, farm_pattern = fpat), force_reread = force_reread_curtailments, tz = tz)
    if (is.null(scada_unfilt)) scada_unfilt <- load_or_read_cache(file.path(cache_dir, "scada_dt_unfilt.fst"),
      function() read_scada_data(dirs, cx$scada_pattern, tz = tz, farm_pattern = fpat), force_reread = force_reread_scada, tz = tz)
    track_unfilt <- load_or_read_cache(file.path(cache_dir, "track_dt_unfilt.fst"),
      function() read_tracks_data(dirs, cx$trackreport_pattern, tz = tz, farm_pattern = fpat), force_reread = force_reread_tracks, tz = tz)

    ## filter_ini/filter_end (nao ini/end bare dentro de DT[...]): curtl_dt_unfilt TEM uma coluna "end"
    filter_ini <- max(f_ini, cx$scada_ini); filter_end <- min(f_end, cx$scada_end)
    scada_f <- as.data.table(scada_unfilt)
    turbinas <- resolve_turbinas_scada(cx$turbinas_scada, scada_f)
    curtl_all <- as.data.table(curtl_unfilt)[turbine %in% turbinas & start >= filter_ini & start <= filter_end]
    curtl_prio <- curtl_all[species %in% trend_priority_species]
    message(sprintf("%s: %d ordens no periodo (%d turbinas com SCADA), %d de especies prioritarias.", farm, nrow(curtl_all), length(turbinas), nrow(curtl_prio)))
    if (nrow(curtl_prio) == 0L) warning(farm, ": sem ordens de especies prioritarias no periodo -- confirmar os dados (cache), a lista trend_priority_species e o periodo.", call. = FALSE)

    ## so' os tracks das ordens em analise (poupa memoria: o dataset de tracks e' o maior)
    track_f <- as.data.table(track_unfilt)[track_id %in% curtl_prio$track_id]
    o <- build_activation_orders(curtl_prio, scada_f, track_f, farm, tz, rotor_radius_m = cx$safe_dist_rotor_radius_m,
                                 start_end_gap_sec = cx$curtailment_start_end_gap_sec, rpm_threshold = cx$safe_dist_rpm_threshold,
                                 speed_trim_q = cx$safe_dist_speed_trim_q, already_slowing_rpm_threshold = cx$safe_dist_already_slowing_rpm)
    message(sprintf("%s: %d ordens com distancia de seguranca calculada (track e SCADA).", farm, nrow(o$safe)))

    ## cobertura por mes: ordens prioritarias com distancia de seguranca / total, e causa das que ficam de fora:
    ## "sem track" = track_id da ordem nao existe nos tracks lidos; "sem RPM no start" = tem track mas nao ha' leitura SCADA fiavel no start
    mon <- function(x) format(x, "%Y-%m", tz = tz)
    ord_m <- copy(o$orders)[, `:=`(month = mon(start), has_track = track_id %in% track_f$track_id, has_safe = track_id %in% o$safe$track_id)]
    cov_m <- ord_m[, .(orders = .N, with_track = sum(has_safe), no_track = sum(!has_track), no_rpm = sum(has_track & !has_safe)), by = month][order(month)]
    cov_m[, pct := round(100 * with_track / orders)]
    low <- cov_m[pct < 80]
    if (nrow(low) > 0L) warning(sprintf("%s: menos de 80%% das ordens de especies prioritarias tem distancia de seguranca (a figura de ativacao e margem fica pobre nesses meses): %s. 'sem track' = o track da ordem nao esta nos ficheiros TrackReport lidos; 'sem RPM no start' = ha' track mas nao ha' leitura SCADA fiavel no start da ordem. check_response_trend_data.R mostra a cobertura de cada ficheiro.",
                                 farm, paste(sprintf("%s %d%% (%d de %d; sem track %d, sem RPM no start %d)", low$month, low$pct, low$with_track, low$orders, low$no_track, low$no_rpm), collapse = "; ")), call. = FALSE)

    fmt <- function(x) if (length(x) == 0L || all(is.na(x))) "-" else format(x, "%Y-%m-%d")
    sources <- data.frame(
      Farm = farm, Dataset = "Tracks", `Available: first` = fmt(min(track_unfilt$timestamp)), `Available: last` = fmt(max(track_unfilt$timestamp)),
      `Available: rows` = format(nrow(track_unfilt), big.mark = ","), check.names = FALSE, stringsAsFactors = FALSE)
    list(farm = farm, tz = tz, n_turbines = length(turbinas), n_orders_all = nrow(curtl_all), orders = o$orders, safe = o$safe, sources = sources,
         rpm_threshold = cx$safe_dist_rpm_threshold, gap_sec = cx$curtailment_start_end_gap_sec, speed_q = cx$safe_dist_speed_trim_q)
  }

  act_res <- lapply(act_farms, function(f) {
    if (f == trend_farm) activation_farm_orders(f, curtl_unfilt = curtl_dt_unfilt, scada_unfilt = scada_dt_unfilt) else activation_farm_orders(f)
  })
  names(act_res) <- act_farms
  act_orders <- rbindlist(lapply(act_res, `[[`, "orders")); act_safe <- rbindlist(lapply(act_res, `[[`, "safe"))
  if (length(unique(vapply(act_res, function(r) r$tz, character(1)))) > 1L) warning("Parques com fusos diferentes: a grelha semanal usa ", proj_timezone, call. = FALSE)
  step("Ativacao: calculo concluido; a agregar por semana")
  act_grid <- response_week_grid(ini, end, proj_timezone)
  w_dist   <- weekly_activation_summary(act_safe, "x2d", act_grid, act_farms)
  w_margin <- weekly_activation_summary(act_safe, "dist_margin_m", act_grid, act_farms)
  w_crit   <- weekly_critical_share(act_safe, act_grid, act_farms)
  act_overall <- list(distance = overall_activation_summary(act_safe, "x2d", act_farms), margin = overall_activation_summary(act_safe, "dist_margin_m", act_farms),
                      critical = act_safe[!is.na(status), .(n = .N, n_crit = sum(status == "Crit"), pct_crit = round(100 * mean(status == "Crit"), 1)), by = farm][data.table(farm = act_farms), on = "farm"])
  act_monthly <- monthly_activation_summary(act_orders, act_safe, proj_timezone)
  act_orders_table <- data.frame(Farm = act_farms, `Turbines with SCADA (n)` = vapply(act_res, `[[`, integer(1), "n_turbines"),
                                 `Orders, all species (n)` = vapply(act_res, `[[`, integer(1), "n_orders_all"),
                                 `Orders, priority species (n)` = vapply(act_res, function(r) nrow(r$orders), integer(1)),
                                 `With a safe distance (n)` = vapply(act_res, function(r) nrow(r$safe), integer(1)), check.names = FALSE)
  act_fig <- list(p = plot_activation_combined(w_dist, w_margin, w_crit, trend_min_n_activation, trend_band_activation), h = 7.4,
                  legend = activation_legend_combined(trend_min_n_activation, trend_band_activation), w = 15.6 / 2.54)
}


##
## 5. Graficos ----
##

step("Graficos (PNG)")

combined_plots <- by_th(function(th) list(p = plot_response_trend_combined(weekly_all[[as.character(th)]], th, trend_min_n_combined, show_ci = trend_ci_combined), h = 6.2, legend = response_trend_legend_combined(th, trend_min_n_combined, trend_ci_combined)))
trend_turbine_plot_width_in <- 15.6 / 2.54      # largura dos graficos por turbina: 15.6 cm
turbine_latency_plot <- list(w = trend_turbine_plot_width_in, legend = response_trend_legend_turbine("latency", trend_thresholds[1L], trend_min_n_turbine, trend_ci_turbine), p = plot_response_trend_by_turbine(weekly_turbine[[1L]], "latency", trend_thresholds[1L], trend_min_n_turbine, show_ci = trend_ci_turbine),
                             h = response_trend_turbine_height(weekly_turbine[[1L]]))
turbine_shutdown_plots <- by_th(function(th) list(w = trend_turbine_plot_width_in, legend = response_trend_legend_turbine("shutdown", th, trend_min_n_turbine, trend_ci_turbine), p = plot_response_trend_by_turbine(weekly_turbine[[as.character(th)]], "shutdown", th, trend_min_n_turbine, show_ci = trend_ci_turbine),
                                                  h = response_trend_turbine_height(weekly_turbine[[as.character(th)]])))

within_combined_plots <- by_th(function(th) list(p = plot_response_within_combined(weekly_all[[as.character(th)]], trend_within_sec, trend_min_n_combined, show_ci = trend_ci_combined), h = 4.2,
                                                 legend = response_within_legend_combined(th, trend_within_sec, trend_min_n_combined, trend_ci_combined)))
within_turbine_plots <- by_th(function(th) list(w = trend_turbine_plot_width_in, legend = response_within_legend_turbine(th, trend_within_sec, trend_min_n_turbine, trend_ci_turbine),
                                                p = plot_response_within_by_turbine(weekly_turbine[[as.character(th)]], trend_within_sec, trend_min_n_turbine, show_ci = trend_ci_turbine),
                                                h = response_trend_turbine_height(weekly_turbine[[as.character(th)]])))

for (th in trend_thresholds) {
  ggsave(out_file(sprintf("response_trend_within%ss_combined_%srpm", trend_within_sec, th), "png"), within_combined_plots[[as.character(th)]]$p, width = 180, height = 110, units = "mm", dpi = 300, bg = "white")
  ggsave(out_file(sprintf("response_trend_within%ss_combined_%srpm_standalone", trend_within_sec, th), "png"),
         response_trend_standalone(within_combined_plots[[as.character(th)]]$p, response_within_standalone_text_combined(th, trend_within_sec, trend_min_n_combined, trend_ci_combined)),
         width = 180, height = 125, units = "mm", dpi = 300, bg = "white")
  ggsave(out_file(sprintf("response_trend_within%ss_by_turbine_%srpm", trend_within_sec, th), "png"), within_turbine_plots[[as.character(th)]]$p,
         width = 156, height = 25.4 * within_turbine_plots[[as.character(th)]]$h, units = "mm", dpi = 300, bg = "white", limitsize = FALSE)
  ggsave(out_file(sprintf("response_trend_within%ss_by_turbine_%srpm_standalone", trend_within_sec, th), "png"),
         response_trend_standalone(within_turbine_plots[[as.character(th)]]$p, response_within_standalone_text_turbine(th, trend_within_sec, trend_min_n_turbine, trend_ci_turbine)),
         width = 156, height = 25.4 * within_turbine_plots[[as.character(th)]]$h + 14, units = "mm", dpi = 300, bg = "white", limitsize = FALSE)
  ggsave(out_file(sprintf("response_trend_combined_%srpm", th), "png"), combined_plots[[as.character(th)]]$p,
         width = 180, height = 150, units = "mm", dpi = 300, bg = "white")
  # versao STANDALONE (titulo + notas na imagem, notas em 2 linhas) para partilhar ou colar em apresentacoes
  ggsave(out_file(sprintf("response_trend_combined_%srpm_standalone", th), "png"),
         response_trend_standalone(combined_plots[[as.character(th)]]$p, response_trend_standalone_text_combined(th, trend_min_n_combined, trend_ci_combined)),
         width = 180, height = 165, units = "mm", dpi = 300, bg = "white")
  ggsave(out_file(sprintf("response_trend_by_turbine_%srpm_standalone", th), "png"),
         response_trend_standalone(turbine_shutdown_plots[[as.character(th)]]$p, response_trend_standalone_text_turbine("shutdown", th, trend_min_n_turbine, trend_ci_turbine)),
         width = 156, height = 25.4 * turbine_shutdown_plots[[as.character(th)]]$h + 14, units = "mm", dpi = 300, bg = "white", limitsize = FALSE)
  # versao do mesmo grafico SEM a banda do intervalo de confianca (e, se a banda estiver desligada, COM ela)
  ggsave(out_file(sprintf("response_trend_combined_%srpm_%s_ci", th, if (isTRUE(trend_ci_combined)) "no" else "with"), "png"),
         plot_response_trend_combined(weekly_all[[as.character(th)]], th, trend_min_n_combined, show_ci = !isTRUE(trend_ci_combined)),
         width = 180, height = 150, units = "mm", dpi = 300, bg = "white")
  ggsave(out_file(sprintf("response_trend_by_turbine_%srpm", th), "png"), turbine_shutdown_plots[[as.character(th)]]$p,
         width = 156, height = 25.4 * turbine_shutdown_plots[[as.character(th)]]$h, units = "mm", dpi = 300, bg = "white", limitsize = FALSE)
}
ggsave(out_file("response_trend_by_turbine_latency_standalone", "png"),
       response_trend_standalone(turbine_latency_plot$p, response_trend_standalone_text_turbine("latency", trend_thresholds[1L], trend_min_n_turbine, trend_ci_turbine)),
       width = 156, height = 25.4 * turbine_latency_plot$h + 14, units = "mm", dpi = 300, bg = "white", limitsize = FALSE)
ggsave(out_file("response_trend_by_turbine_latency", "png"), turbine_latency_plot$p,
       width = 156, height = 25.4 * turbine_latency_plot$h, units = "mm", dpi = 300, bg = "white", limitsize = FALSE)


if (isTRUE(trend_include_activation)) {
  ggsave(out_file("activation_combined", "png"), act_fig$p, width = 180, height = 25.4 * act_fig$h, units = "mm", dpi = 300, bg = "white")
  ggsave(out_file("activation_combined_standalone", "png"), response_trend_standalone(act_fig$p, activation_standalone_text(trend_min_n_activation, trend_band_activation)),
         width = 180, height = 25.4 * act_fig$h + 14, units = "mm", dpi = 300, bg = "white")
}


##
## 6. Exportacao (xlsx em ingles) e registo da corrida ----
##

step("Exportacao: xlsx e settings")

run_info <- data.table(
  Item = c("Farm", "Analysis period", "Thresholds (rpm)", "Time limit for the share of orders within the limit (s)", "Min. orders per week for a stable mean (combined / by turbine)", "Turbines (n)", "Orders in the period (n)",
           "Farm settings file", "Latency: drop in rotor speed", "RPM at the start: max. gap before the start (s)", "Search window: buffer after the end of the order (s)",
           "Cut-in rpm", "Time zone", "Code version", "Run"),   # (a seccao de ativacao acrescenta linhas abaixo)
  Value = c(farm_code, sprintf("%s to %s", trend_ini_date, trend_end_date), paste(trend_thresholds, collapse = ", "), as.character(trend_within_sec), sprintf("%d / %d", trend_min_n_combined, trend_min_n_turbine),
            as.character(length(turbinas_trend)), as.character(nrow(curtl_scada_dt)), trend_farm_settings_file,
            sprintf("%.0f%%", 100 * curtailment_latency_decline_pct), as.character(curtailment_start_end_gap_sec), as.character(shutdown_time_buffer_sec),
            as.character(curtailment_cutin_rpm), proj_timezone, code_version, run_stamp))

if (isTRUE(trend_include_activation)) {
  run_info <- rbind(run_info, data.table(
    Item = c("Activation: farms", "Activation: priority species (n)", "Activation: orders of priority species (n)", "Activation: orders with a safe distance (n)",
             "Activation: min. orders per week for a stable value", "Safe distance: rpm threshold (rpm)", "Safe distance: flight speed, upper quantile trimmed"),
    Value = c(paste(act_farms, collapse = ", "), as.character(length(trend_priority_species)),
              paste(sprintf("%s: %d", act_farms, vapply(act_res, function(r) nrow(r$orders), integer(1))), collapse = "; "),
              paste(sprintf("%s: %d", act_farms, vapply(act_res, function(r) nrow(r$safe), integer(1))), collapse = "; "),
              as.character(trend_min_n_activation), as.character(act_res[[1L]]$rpm_threshold), as.character(act_res[[1L]]$speed_q))))
}
xlsx_sheets <- list(
    Weekly_combined = rbindlist(weekly_all),
    Weekly_by_turbine = rbindlist(weekly_turbine),
    Monthly = monthly,
    Overall = rbindlist(overall),
    By_turbine_overall = rbindlist(turbine_overall),
    Orders_latency = latency_dt,
    Orders_time_to_threshold = tt_dt
)
if (isTRUE(trend_include_activation)) {
  xlsx_sheets <- c(xlsx_sheets, list(
    Activation_weekly_distance = w_dist, Activation_weekly_margin = w_margin, Activation_weekly_critical = w_crit,
    Activation_monthly = act_monthly, Activation_overall_distance = act_overall$distance, Activation_overall_margin = act_overall$margin,
    Activation_overall_critical = act_overall$critical, Activation_orders = act_safe))
}
xlsx_sheets$Run_info <- run_info
write_xlsx_local(xlsx_sheets, out_file("response_trend", "xlsx"))

## Settings usados (copia na pasta da corrida) e registo de data/hora/commit
file.copy(file.path(folder_input, trend_farm_settings_file), file.path(folder_output, sprintf("settings_%s_%s.R", trend_tag, run_stamp)), overwrite = TRUE)
file.copy(trend_settings_path, file.path(folder_output, sprintf("settings_trend_%s_%s.R", trend_tag, run_stamp)), overwrite = TRUE)
writeLines(c(sprintf("Run: %s", run_stamp), sprintf("Farm: %s", farm_code), sprintf("Period: %s to %s", trend_ini_date, trend_end_date),
             sprintf("Farm settings: %s", trend_farm_settings_file), sprintf("Code version: %s", code_version)),
           file.path(folder_output, sprintf("run_info_%s_%s.txt", trend_tag, run_stamp)))


##
## 7. Relatorio Word ----
##

step("Relatorio Word (renderizacao)")

## Tabela de dados: o que esta' DISPONIVEL nos ficheiros lidos (toda a cache, pode ir alem do periodo) e a parte
## USADA nesta analise (dentro do periodo): curtailments das turbinas com SCADA com start no periodo; leituras
## SCADA no periodo.
fmt_dt <- function(x) if (length(x) == 0L || all(is.na(x))) "-" else format(x, "%Y-%m-%d %H:%M")
scada_used <- scada_dt[datetime >= filter_ini & datetime <= filter_end]
data_sources_df <- data.frame(
  Dataset = c("Curtailments", "SCADA"),
  `Available: first` = c(fmt_dt(min(curtl_dt_unfilt$start)), fmt_dt(min(scada_dt_unfilt$datetime))),
  `Available: last` = c(fmt_dt(max(curtl_dt_unfilt$start)), fmt_dt(max(scada_dt_unfilt$datetime))),
  `Available: rows` = format(c(nrow(curtl_dt_unfilt), nrow(scada_dt_unfilt)), big.mark = ","),
  `Analysis: first` = c(fmt_dt(min(curtl_scada_dt$start)), fmt_dt(min(scada_used$datetime))),
  `Analysis: last` = c(fmt_dt(max(curtl_scada_dt$start)), fmt_dt(max(scada_used$datetime))),
  `Analysis: rows` = format(c(nrow(curtl_scada_dt), nrow(scada_used)), big.mark = ","),
  check.names = FALSE, stringsAsFactors = FALSE
)

report_params <- list(
  title = sprintf("Evolution of the Response to Curtailments%s - %s", if (isTRUE(trend_include_activation)) " and Safety Distance" else "", project_ref),
  project_ref = project_ref, farm_code = farm_code,
  period_start = trend_ini_date, period_end = trend_end_date,
  analysis_date = format(Sys.time(), "%Y-%m-%d"), username = trend_team, code_version = code_version,
  timezone_name = proj_timezone, thresholds = trend_thresholds, min_n_combined = trend_min_n_combined, min_n_turbine = trend_min_n_turbine, ci_combined = trend_ci_combined,
  n_turbines = length(turbinas_trend), turbines_text = paste(turbinas_trend, collapse = ", "),
  overall = overall, monthly = as.data.frame(monthly), weekly = lapply(weekly_all, as.data.frame),
  turbine_overall = lapply(turbine_overall, as.data.frame),
  combined_plots = combined_plots, within_sec = trend_within_sec, within_combined_plots = within_combined_plots, within_turbine_plots = within_turbine_plots, turbine_latency_plot = turbine_latency_plot, turbine_shutdown_plots = turbine_shutdown_plots,
  decline_pct = curtailment_latency_decline_pct, start_end_gap_sec = curtailment_start_end_gap_sec,
  buffer_after_end_sec = shutdown_time_buffer_sec, cutin_rpm = curtailment_cutin_rpm,
  data_sources = data_sources_df,
  activation = if (isTRUE(trend_include_activation)) list(
    farms = act_farms, species_text = paste(trend_priority_species, collapse = ", "), fig = act_fig,
    overall = act_overall, monthly = as.data.frame(act_monthly), orders_table = act_orders_table,
    data_sources = do.call(rbind, lapply(act_res, `[[`, "sources")), min_n = trend_min_n_activation,
    rpm_threshold = act_res[[1L]]$rpm_threshold, start_end_gap_sec = act_res[[1L]]$gap_sec, speed_q = act_res[[1L]]$speed_q) else NULL,
  xlsx_name = out_name("response_trend", "xlsx", trend_tag, run_stamp)
)

if (isTRUE(generate_report)) {
  build_idf_report(
    output_file    = out_file("Response_Trend_Report", "docx"),
    report_params  = report_params,
    template       = "report/response_trend_report_template.rmd",
    reference_docx = file.path(folder_input, "Mod.001.05_template_documentos_gerais.docx")
  )
} else {
  message("generate_report = FALSE -- .docx NAO gerado (tabelas no ambiente e no xlsx em ", folder_output, ").")
}
step("Concluido")
message("Concluido: ", folder_output)
