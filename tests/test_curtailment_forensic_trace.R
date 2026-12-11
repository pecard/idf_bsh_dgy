##
## Teste com dados simulados para R/curtailment_forensic_trace.R
##
## Cobre find_high_curtailment_days() e build_forensic_trace() com valores
## calculados a mao (mesma logica dos outros testes desta sessao); reaproveita
## time_to_rpm_thresholds() e compute_safe_distance(), ja validados nos seus
## proprios testes -- aqui o foco e a logica NOVA (dcast/merge/filtro por
## turbina+dia, deteccao automatica de timezone). plot_forensic_rpm() so tem
## um smoke test (confirma que corre sem erro e devolve um plotly) -- o
## resultado visual/interativo tem de ser inspecionado no RStudio.
##
## Correr: source("tests/test_curtailment_forensic_trace.R")
##
## Depende de: data.table, plotly
##

source("R/curtailment_response.R")
source("R/curtailment_shutdown_time.R")
source("R/curtailment_safe_distance.R")
source("R/curtailment_forensic_trace.R")


##
## Cenarios sinteticos -- turbina TFOR1, dia 2026-05-01, com 4 curtailments:
##   TFA1 (08:00) -- "OK", full_speed, nunca atinge 1rpm (testa NA no dcast)
##   TFB1 (14:00) -- "Crit", full_speed, atinge 2rpm E 1rpm
##   TFC1 (18:00) -- "OK", already_slowing (start_rpm=4 < 6)
##   TFH1 (20:00) -- match de baseline INVALIDO (start a 4s da leitura SCADA
##                   mais proxima, tolerancia e' 2s) -- caso central desta
##                   correcao: fica de fora do tt_dt/safe_dist_dt, mas TEM de
##                   continuar em forensic_dt (com metricas de RPM a NA),
##                   nao pode desaparecer da tabela
## + TFD1 (turbina TFOR1, dia 2026-05-02) -- testa filtro de DIA
## + TFE1 (turbina TFOR2, dia 2026-05-01) -- testa filtro de TURBINA
##

## TFA1 -- reaproveita os valores do TDA1 (ver test_curtailment_safe_distance.R) --
base_a <- as.POSIXct("2026-05-01 08:00:00", tz = "UTC")
scada_a <- data.table(
  turbinelabel = "TFOR1", datetime = base_a + c(0, 10, 20, 30),
  value = c(12, 8, 3, 1.5), readingname = "RPM"
)
curtl_a <- data.table(turbine = "TFOR1", track_id = "TFA1", species = "Golden-Eagle",
                      start = base_a + 0.2, end = base_a + 60)
track_a <- data.table(
  track_id = "TFA1", timestamp = base_a + c(-10, -8, -6, -4, -2),
  dist = rep(1000, 5), speed_ms = c(8, 9, 10, 11, 50)
)
## esperado: time_to_2rpm_sec=29.8, time_to_1rpm_sec=NA (nunca atinge 1rpm na janela),
## track_started = base_a - 10, x2d=1000, avg_speed_ms=9.5, min_safe_dist_m=283.1,
## dist_margin_m=716.9, status="OK", start_rpm=12 -> turbine_state="full_speed"

## TFB1 -- reaproveita os valores do TDB1, estendido para tambem atingir 1rpm --
base_b <- as.POSIXct("2026-05-01 14:00:00", tz = "UTC")
scada_b <- data.table(
  turbinelabel = "TFOR1", datetime = base_b + c(0, 10, 20, 30, 40, 50, 60),
  value = c(12, 10, 8, 6, 4, 1.8, 0.8), readingname = "RPM"
)
curtl_b <- data.table(turbine = "TFOR1", track_id = "TFB1", species = "Steppe-Eagle",
                      start = base_b + 0.1, end = base_b + 90)
track_b <- data.table(
  track_id = "TFB1", timestamp = base_b + c(-20, -18, -16, -14, -12),
  dist = rep(300, 5), speed_ms = c(20, 21, 22, 23, 90)
)
## esperado: time_to_2rpm_sec = 50-0.1 = 49.9, time_to_1rpm_sec = 60-0.1 = 59.9,
## track_started = base_b - 20, x2d=300, avg_speed_ms=21.5, min_safe_dist_m=1072.85,
## dist_margin_m=-772.85, status="Crit", start_rpm=12 -> turbine_state="full_speed"

## TFC1 -- reaproveita os valores do TDG1 (already_slowing), estendido a 1rpm --
base_c <- as.POSIXct("2026-05-01 18:00:00", tz = "UTC")
scada_c <- data.table(
  turbinelabel = "TFOR1", datetime = base_c + c(0, 5, 8),
  value = c(4, 1.5, 0.9), readingname = "RPM"
)
curtl_c <- data.table(turbine = "TFOR1", track_id = "TFC1", species = "Golden-Eagle",
                      start = base_c + 0.05, end = base_c + 15)
track_c <- data.table(
  track_id = "TFC1", timestamp = base_c + c(-3, -2, -1),
  dist = rep(150, 3), speed_ms = c(6, 7, 8)
)
## esperado: time_to_2rpm_sec = 5-0.05 = 4.95, time_to_1rpm_sec = 8-0.05 = 7.95,
## track_started = base_c - 3, x2d=150, avg_speed_ms=6.5, min_safe_dist_m=32.175,
## dist_margin_m=117.825, status="OK", start_rpm=4 -> turbine_state="already_slowing"

## TFH1 -- match de baseline invalido (start a 4s da leitura mais proxima, > tolerancia 2s) --
base_h <- as.POSIXct("2026-05-01 20:00:00", tz = "UTC")
scada_h <- data.table(
  turbinelabel = "TFOR1", datetime = base_h + c(0, 10),
  value = c(10, 1), readingname = "RPM"
)
curtl_h <- data.table(turbine = "TFOR1", track_id = "TFH1", species = "Golden-Eagle",
                      start = base_h + 4, end = base_h + 20)
track_h <- data.table(
  track_id = "TFH1", timestamp = base_h + c(-2, -1),
  dist = rep(700, 2), speed_ms = c(9, 10)
)
## esperado: EXCLUIDO de tt_dt/safe_dist_dt (match invalido), mas presente em
## forensic_dt com turbine/species/start/end/track_started preenchidos e
## start_rpm/time_to_Xrpm_sec/x2d/avg_speed_ms/min_safe_dist_m/status/turbine_state = NA

## TFD1 -- mesma turbina TFOR1, mas OUTRO DIA (2026-05-02) -- testa filtro de dia --
base_d <- as.POSIXct("2026-05-02 08:00:00", tz = "UTC")
scada_d <- data.table(
  turbinelabel = "TFOR1", datetime = base_d + c(0, 10),
  value = c(10, 1.5), readingname = "RPM"
)
curtl_d <- data.table(turbine = "TFOR1", track_id = "TFD1", species = "Golden-Eagle",
                      start = base_d + 0.1, end = base_d + 20)
track_d <- data.table(
  track_id = "TFD1", timestamp = base_d + c(-5, -4, -3),
  dist = rep(500, 3), speed_ms = c(5, 6, 7)
)

## TFE1 -- OUTRA TURBINA (TFOR2), mesmo dia 2026-05-01 -- testa filtro de turbina --
base_e <- as.POSIXct("2026-05-01 09:00:00", tz = "UTC")
scada_e <- data.table(
  turbinelabel = "TFOR2", datetime = base_e + c(0, 10),
  value = c(10, 1.5), readingname = "RPM"
)
curtl_e <- data.table(turbine = "TFOR2", track_id = "TFE1", species = "Golden-Eagle",
                      start = base_e + 0.1, end = base_e + 20)
track_e <- data.table(
  track_id = "TFE1", timestamp = base_e + c(-5, -4, -3),
  dist = rep(400, 3), speed_ms = c(5, 6, 7)
)

scada_all <- rbindlist(list(scada_a, scada_b, scada_c, scada_h, scada_d, scada_e))
curtl_all <- rbindlist(list(curtl_a, curtl_b, curtl_c, curtl_h, curtl_d, curtl_e))
track_all <- rbindlist(list(track_a, track_b, track_c, track_h, track_d, track_e))

tt_dt <- time_to_rpm_thresholds(curtl_all, scada_all, thresholds = c(2, 1), start_end_gap_sec = 2)
safe_dist_dt <- compute_safe_distance(curtl_all, scada_all, track_all, rotor_radius_m = 0,
                                      start_end_gap_sec = 2, rpm_threshold = 2, speed_trim_q = 0.95)


## 1. find_high_curtailment_days() ------------------------------------------

days_tfor1 <- find_high_curtailment_days(curtl_all, "TFOR1", min_curtailments = 3)

cat("\n===== find_high_curtailment_days(curtl_all, 'TFOR1', min_curtailments = 3) =====\n")
print(days_tfor1)
cat(sprintf(
  "\nEsperado: 1 linha, day=2026-05-01, n_curtailments=4 (TFA1,TFB1,TFC1,TFH1 -- 2026-05-02 tem so 1, fica de fora) -- %s\n",
  if (nrow(days_tfor1) == 1 && days_tfor1$day[1] == as.Date("2026-05-01") && days_tfor1$n_curtailments[1] == 4) "OK" else "FALHOU"
))


## 2. build_forensic_trace() -------------------------------------------------

forensic_dt <- build_forensic_trace("TFOR1", "2026-05-01", curtl_all, tt_dt, safe_dist_dt, track_all)

cat("\n===== build_forensic_trace('TFOR1', '2026-05-01', ...) =====\n")
print(forensic_dt[, .(track_id, species, start, track_started, time_to_2rpm_sec, time_to_1rpm_sec,
                      x2d, avg_speed_ms, min_safe_dist_m, dist_margin_m, status, turbine_state)])

expected_f <- data.table(
  track_id            = c("TFA1", "TFB1", "TFC1"),
  expected_t2         = c(29.8, 49.9, 4.95),
  expected_t1         = c(NA, 59.9, 7.95),
  expected_started    = c(base_a - 10, base_b - 20, base_c - 3),
  expected_x2d        = c(1000, 300, 150),
  expected_speed      = c(9.5, 21.5, 6.5),
  expected_min_safe   = c(283.1, 1072.85, 32.175),
  expected_margin     = c(716.9, -772.85, 117.825),
  expected_status     = c("OK", "Crit", "OK"),
  expected_state      = c("full_speed", "full_speed", "already_slowing")
)

## TFH1 verificado a parte (abaixo) -- so estas 3 tem metricas de RPM completas
check_f <- merge(forensic_dt[track_id != "TFH1"], expected_f, by = "track_id")
close_or_na <- function(a, b, tol = 0.05) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < tol)

check_f[, `:=`(
  t2_ok      = close_or_na(time_to_2rpm_sec, expected_t2),
  t1_ok      = close_or_na(time_to_1rpm_sec, expected_t1),
  started_ok = track_started == expected_started,
  x2d_ok     = close_or_na(x2d, expected_x2d),
  speed_ok   = close_or_na(avg_speed_ms, expected_speed),
  minsafe_ok = close_or_na(min_safe_dist_m, expected_min_safe),
  margin_ok  = close_or_na(dist_margin_m, expected_margin),
  status_ok  = status == expected_status,
  state_ok   = turbine_state == expected_state
)]

cat("\n===== Verificacao build_forensic_trace() =====\n")
print(check_f[, .(track_id, t2_ok, t1_ok, started_ok, x2d_ok, speed_ok, minsafe_ok, margin_ok, status_ok, state_ok)])

n_ok <- sum(check_f$t2_ok & check_f$t1_ok & check_f$started_ok & check_f$x2d_ok &
           check_f$speed_ok & check_f$minsafe_ok & check_f$margin_ok & check_f$status_ok & check_f$state_ok)
cat(sprintf("\nResultado: %d/%d casos corretos.\n", n_ok, nrow(check_f)))

cat(sprintf(
  "\nOrdem por 'start' (TFA1 08:00 < TFB1 14:00 < TFC1 18:00 < TFH1 20:00): %s -- %s\n",
  paste(forensic_dt$track_id, collapse = " < "),
  if (identical(forensic_dt$track_id, c("TFA1", "TFB1", "TFC1", "TFH1"))) "OK" else "FALHOU"
))

cat(sprintf(
  "\nTFD1 (2026-05-02) e TFE1 (TFOR2) ficam de fora: %d linhas com esses track_id (esperado: 0) -- %s\n",
  nrow(forensic_dt[track_id %in% c("TFD1", "TFE1")]),
  if (nrow(forensic_dt[track_id %in% c("TFD1", "TFE1")]) == 0) "OK" else "FALHOU"
))


## TFH1 -- o caso central desta correcao: match de baseline invalido (excluido
## de tt_dt/safe_dist_dt), mas TEM de continuar em forensic_dt -----------------
tfh1 <- forensic_dt[track_id == "TFH1"]
cat("\n===== Verificacao TFH1 (match de baseline invalido, deve continuar na tabela) =====\n")
print(tfh1[, .(track_id, turbine, species, start, end, track_started,
               start_rpm, time_to_2rpm_sec, time_to_1rpm_sec,
               x2d, avg_speed_ms, min_safe_dist_m, status, turbine_state)])
tfh1_ok <- nrow(tfh1) == 1 &&
  tfh1$turbine == "TFOR1" && tfh1$species == "Golden-Eagle" &&
  tfh1$start == base_h + 4 && tfh1$end == base_h + 20 &&
  tfh1$track_started == base_h - 2 &&
  is.na(tfh1$start_rpm) && is.na(tfh1$time_to_2rpm_sec) && is.na(tfh1$time_to_1rpm_sec) &&
  is.na(tfh1$x2d) && is.na(tfh1$avg_speed_ms) && is.na(tfh1$min_safe_dist_m) &&
  is.na(tfh1$status) && is.na(tfh1$turbine_state)
cat(sprintf(
  "\nEsperado: 1 linha, turbine/species/start/end/track_started preenchidos, resto NA -- %s\n",
  if (tfh1_ok) "OK" else "FALHOU"
))


## Dia sem nenhum curtailment -- tem de devolver 0 linhas sem erro -----------
forensic_empty <- build_forensic_trace("TFOR1", "2026-05-03", curtl_all, tt_dt, safe_dist_dt, track_all)
cat(sprintf(
  "\nbuild_forensic_trace() num dia sem curtailments: %d linhas (esperado: 0) -- %s\n",
  nrow(forensic_empty), if (nrow(forensic_empty) == 0) "OK" else "FALHOU"
))


## 3. plot_forensic_rpm() -- smoke test (so confirma que corre e devolve plotly) ----

p <- plot_forensic_rpm(forensic_dt, scada_all, "TFOR1", "2026-05-01")

cat("\n===== plot_forensic_rpm() smoke test =====\n")
cat(sprintf("Devolve objeto plotly: %s (esperado: TRUE)\n", inherits(p, "plotly")))
cat("Inspecionar visualmente no RStudio: 4 barras/linhas cinzentas (TFA1 08:00, TFB1 14:00, TFC1 18:00, TFH1 20:00),\n")
cat("cruzes azuis (2rpm) em TFA1/TFB1/TFC1, cruzes vermelhas (1rpm) so em TFB1/TFC1 (TFA1 nunca atinge 1rpm,\n")
cat("TFH1 nao tem cruzes -- match de baseline invalido, mas a barra/linha cinzenta tem de aparecer na mesma).\n")
cat("Passar o rato sobre a curva de RPM deve mostrar timestamp+RPM; sobre as barras/linhas cinzentas deve\n")
cat("mostrar track_id/especie/start/end/status; sobre as cruzes deve mostrar o track_id e o tempo ate ao limiar.\n")
cat("Nota: os dados de RPM sinteticos sao clusters muito esparsos (so 2-7 pontos cada) --\n")
cat("a linha vai parecer artificial entre clusters (liga em linha reta). Com scada_dt real (~10s\n")
cat("de resolucao) a curva fica continua como no portal -- isto e so para confirmar que a funcao corre.\n")


## 4. Deteccao automatica de timezone -- turbina TFOR1, curtailment em Asia/Samarkand
## (UTC+5), SEM passar tz= a nenhuma funcao -- tem de derivar da propria coluna
## 'start'. Se as funcoes usassem "UTC" a martelo (bug real detetado com dados
## reais de BSH54), este curtailment as 2026-06-01 01:00 local cairia em
## 2026-05-31 (UTC), um dia a menos -- exatamente o sintoma reportado -----------

base_i <- as.POSIXct("2026-06-01 01:00:00", tz = "Asia/Samarkand")
scada_i <- data.table(
  turbinelabel = "TFOR1", datetime = base_i + c(0, 10),
  value = c(10, 1.5), readingname = "RPM"
)
curtl_i <- data.table(turbine = "TFOR1", track_id = "TFI1", species = "Golden-Eagle",
                      start = base_i + 0.1, end = base_i + 20)
track_i <- data.table(
  track_id = "TFI1", timestamp = base_i + c(-5, -4, -3),
  dist = rep(600, 3), speed_ms = c(5, 6, 7)
)

tt_dt_i       <- time_to_rpm_thresholds(curtl_i, scada_i, thresholds = c(2, 1))
safe_dist_dt_i <- compute_safe_distance(curtl_i, scada_i, track_i, rotor_radius_m = 0)

days_tz <- find_high_curtailment_days(curtl_i, "TFOR1", min_curtailments = 1)
cat("\n===== Deteccao automatica de timezone (Asia/Samarkand, sem passar tz=) =====\n")
print(days_tz)
cat(sprintf(
  "\nfind_high_curtailment_days(): esperado day=2026-06-01 (NAO 2026-05-31, que seria o\nresultado errado com \"UTC\" a martelo) -- %s\n",
  if (nrow(days_tz) == 1 && days_tz$day[1] == as.Date("2026-06-01")) "OK" else "FALHOU"
))

forensic_tz <- build_forensic_trace("TFOR1", "2026-06-01", curtl_i, tt_dt_i, safe_dist_dt_i, track_i)
cat(sprintf(
  "build_forensic_trace('TFOR1', '2026-06-01', ...) sem passar tz=: %d linha(s) (esperado: 1) -- %s\n",
  nrow(forensic_tz), if (nrow(forensic_tz) == 1) "OK" else "FALHOU"
))


## 5. find_slow_response_days() -- dias com curtailments de resposta tardia
## (mais arriscados: a ave pode atingir a zona do rotor ainda a girar
## demasiado depressa). Dataset isolado, dedicado a este teste ------------------
##   TFJ1 (TFOR1, 2026-05-10 09:00) -- lento, 119.9s ate 2rpm
##   TFJ2 (TFOR1, 2026-05-10 09:05) -- lento, 99.9s ate 2rpm (mesma turbina+dia que TFJ1)
##   TFK1 (TFOR2, 2026-05-12 15:00) -- lento, 94.95s ate 2rpm (turbina+dia diferentes)
##   TFL1 (TFOR1, 2026-05-10 09:10) -- rapido, 19.9s -- NAO deve entrar (< min_time_sec)

base_j <- as.POSIXct("2026-05-10 09:00:00", tz = "UTC")
scada_j <- data.table(turbinelabel = "TFOR1", datetime = base_j + c(0, 60, 120),
                      value = c(12, 5, 1.8), readingname = "RPM")
curtl_j <- data.table(turbine = "TFOR1", track_id = "TFJ1", species = "Golden-Eagle",
                      start = base_j + 0.1, end = base_j + 150)
track_j <- data.table(track_id = "TFJ1", timestamp = base_j + c(-5, -4, -3),
                      dist = rep(800, 3), speed_ms = c(10, 11, 12))
## esperado: time_to_2rpm_sec = 120 - 0.1 = 119.9

base_j2 <- base_j + 300
scada_j2 <- data.table(turbinelabel = "TFOR1", datetime = base_j2 + c(0, 50, 100),
                       value = c(11, 6, 1.9), readingname = "RPM")
curtl_j2 <- data.table(turbine = "TFOR1", track_id = "TFJ2", species = "Golden-Eagle",
                       start = base_j2 + 0.1, end = base_j2 + 120)
track_j2 <- data.table(track_id = "TFJ2", timestamp = base_j2 + c(-5, -4, -3),
                       dist = rep(700, 3), speed_ms = c(9, 10, 11))
## esperado: time_to_2rpm_sec = 100 - 0.1 = 99.9

base_k <- as.POSIXct("2026-05-12 15:00:00", tz = "UTC")
scada_k <- data.table(turbinelabel = "TFOR2", datetime = base_k + c(0, 50, 95, 100),
                      value = c(11, 6, 1.9, 1.5), readingname = "RPM")
curtl_k <- data.table(turbine = "TFOR2", track_id = "TFK1", species = "Steppe-Eagle",
                      start = base_k + 0.05, end = base_k + 120)
track_k <- data.table(track_id = "TFK1", timestamp = base_k + c(-5, -4, -3),
                      dist = rep(900, 3), speed_ms = c(8, 9, 10))
## esperado: time_to_2rpm_sec = 95 - 0.05 = 94.95

base_l <- base_j + 600
scada_l <- data.table(turbinelabel = "TFOR1", datetime = base_l + c(0, 10, 20),
                      value = c(12, 3, 1.5), readingname = "RPM")
curtl_l <- data.table(turbine = "TFOR1", track_id = "TFL1", species = "Golden-Eagle",
                      start = base_l + 0.1, end = base_l + 30)
track_l <- data.table(track_id = "TFL1", timestamp = base_l + c(-5, -4, -3),
                      dist = rep(500, 3), speed_ms = c(7, 8, 9))
## esperado: time_to_2rpm_sec = 20 - 0.1 = 19.9 -- rapido, fica de fora

curtl_slow_all  <- rbindlist(list(curtl_j, curtl_j2, curtl_k, curtl_l))
scada_slow_all  <- rbindlist(list(scada_j, scada_j2, scada_k, scada_l))
track_slow_all  <- rbindlist(list(track_j, track_j2, track_k, track_l))

safe_dist_dt_slow <- compute_safe_distance(curtl_slow_all, scada_slow_all, track_slow_all, rotor_radius_m = 0,
                                           start_end_gap_sec = 2, rpm_threshold = 2, speed_trim_q = 0.95)

slow_days <- find_slow_response_days(safe_dist_dt_slow, min_time_sec = 90)
cat("\n===== find_slow_response_days(safe_dist_dt_slow, min_time_sec = 90) =====\n")
print(slow_days)
slow_days_ok <- nrow(slow_days) == 2 &&
  slow_days$turbine[1] == "TFOR1" && slow_days$day[1] == as.Date("2026-05-10") &&
  slow_days$n_slow[1] == 2 && abs(slow_days$max_time_to_threshold_sec[1] - 119.9) < 0.05 &&
  slow_days$turbine[2] == "TFOR2" && slow_days$day[2] == as.Date("2026-05-12") &&
  slow_days$n_slow[2] == 1 && abs(slow_days$max_time_to_threshold_sec[2] - 94.95) < 0.05
cat(sprintf(
  "\nEsperado: 2 linhas -- TFOR1/2026-05-10 (n_slow=2, max=119.9, TFJ1+TFJ2) primeiro,\nTFOR2/2026-05-12 (n_slow=1, max=94.95, TFK1) segundo. TFL1 (19.9s) fica de fora -- %s\n",
  if (slow_days_ok) "OK" else "FALHOU"
))

slow_days_tfor2 <- find_slow_response_days(safe_dist_dt_slow, min_time_sec = 90, turbine_id = "TFOR2")
cat(sprintf(
  "\nfind_slow_response_days(..., turbine_id = 'TFOR2'): %d linha(s) (esperado: 1, so TFOR2) -- %s\n",
  nrow(slow_days_tfor2), if (nrow(slow_days_tfor2) == 1 && slow_days_tfor2$turbine[1] == "TFOR2") "OK" else "FALHOU"
))

slow_days_none <- find_slow_response_days(safe_dist_dt_slow, min_time_sec = 200)
cat(sprintf(
  "\nfind_slow_response_days(..., min_time_sec = 200): %d linha(s) (esperado: 0, nenhum chega aos 200s) -- %s\n",
  nrow(slow_days_none), if (nrow(slow_days_none) == 0) "OK" else "FALHOU"
))
