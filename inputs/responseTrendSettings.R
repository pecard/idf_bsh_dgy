##
## Settings -- evolucao SEMANAL da resposta a curtailments (latencia e tempo ate' um limiar de RPM)
## run_response_trend.R
##
## Os parametros de leitura (pastas, padroes dos ficheiros, fuso) e de calculo (queda de RPM da
## latencia, tolerancia do RPM no start, buffer da janela de procura, cut-in, turbinas) vem do
## settings MENSAL do parque (trend_farm_settings_file) -- os mesmos valores dos relatorios
## mensais, para os numeros serem comparaveis. Aqui ficam so' os literais desta analise.
##

## Parque: "BSH" ou "DGY". Os parametros de leitura e de calculo vem do settings MENSAL desse parque
## (monthlyReportSettings_<parque>.R)
trend_farm <- "BSH"
trend_farm_settings_file <- sprintf("monthlyReportSettings_%s.R", trend_farm)

## Leitura dos ficheiros BRUTOS: FALSE = usa a CACHE em disco (cache/<parque>/*.fst) e NAO ve ficheiros novos na
## pasta de dados; TRUE = relê os ficheiros brutos desse dataset e regrava a cache (que e' partilhada com os
## relatorios mensais e anual do mesmo parque). Depois de descarregar ficheiros novos, pôr TRUE no dataset
## correspondente para UMA corrida e voltar a FALSE. (Valores escritos aqui: este ficheiro manda sempre.)
force_reread_curtailments <- FALSE   # ficheiros Curtailments_...
force_reread_scada        <- FALSE   # ficheiros SCADA_...
force_reread_tracks       <- FALSE   # ficheiros TrackReport_... (so' usados na seccao de ativacao/margem de seguranca)

## Periodo da analise (datas locais do parque, inclusivo): editar aqui
trend_ini_date <- "2026-07-01"
trend_end_date <- "2026-11-30"

## Limiar(es) de RPM do tempo ate' parar. 2 primeiro; para incluir 1 e 0: c(2, 1, 0)
## (0 rpm raramente e' atingido: espera-se muitas ordens sem valor nesse limiar)
trend_thresholds <- 2

## Limite de tempo (s) para a % de ordens que atingem o limiar: percentagem das ordens avaliadas cujo tempo ate' ao
## limiar de RPM e' <= este valor (objetivo operacional de paragem). As ordens que nunca atingem o limiar contam como "fora".
trend_within_sec <- 60

## Semanas com menos de N ordens que atingiram o valor: pontos ocos nos graficos (media instavel); nao ha'
## exclusao de dados. O erro-padrao da media e' sd / sqrt(n): n = 30 da' ~1/5.5 do desvio padrao. No grafico
## COMBINADO (centenas de ordens por semana) usa-se um limiar mais alto do que nos paineis POR TURBINA
## (poucas ordens por semana cada).
trend_min_n_combined <- 30
trend_min_n_turbine  <- 5

## Banda do intervalo de confianca de 95% da media semanal: no grafico combinado (ligada) e nos paineis
## por turbina (desligada por omissao: com poucas ordens por turbina as bandas sao muito largas)
trend_ci_combined <- TRUE
trend_ci_turbine  <- FALSE

## Equipa que assina o relatorio
trend_team <- "Paulo Cardoso; Sandra Rodrigues"


##
## Seccao "Activation and safety distance for priority species" (distancia de ativacao, margem de seguranca, % de ordens
## criticas -- so' especies prioritarias; precisa dos tracks)
##

## FALSE = so' a tendencia da resposta (nao le os tracks)
trend_include_activation <- TRUE

## Especies prioritarias desta seccao (substitui a lista `prioritysp` do settings mensal do parque)
trend_priority_species <- c(
  'Bearded-Vulture',
  'Booted-Eagle',
  'Cinereous-Vulture',
  'Egyptian-Vulture',
  'Eurasian-Or-Himalayan-Griffon',
  'Golden-Eagle',
  'Imperial-Eagle',
  'Saker-Falcon',
  'Short-Toed-Snake-Eagle',
  'Steppe-Eagle',
  'White-Tailed-Eagle'
)

## Parques desenhados na MESMA figura da seccao (cor = parque). NULL = so' o parque desta corrida (trend_farm); para
## comparar, ex: c("BSH", "DGY") -- tem de incluir trend_farm; cada parque precisa das caches de curtailments, SCADA e tracks
trend_activation_farms <- NULL

## Semanas com menos de N ordens com distancia de seguranca: pontos ocos (mediana instavel)
trend_min_n_activation <- 10

## Bandas da figura: intervalo interquartil (distancia, margem) e intervalo de Wilson de 95% (% de ordens criticas)
trend_band_activation <- TRUE
