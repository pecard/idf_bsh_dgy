##
## Settings -- evolucao SEMANAL da distancia de ativacao, duracao e margem de seguranca dos curtailments
## (especies prioritarias), varios parques na mesma figura
## run_activation_trend.R
##
## Os parametros de leitura (pastas, padroes dos ficheiros, fuso, lista de especies prioritarias, turbinas) e de calculo
## (tolerancia do RPM no start, limiar de rpm da distancia de seguranca, velocidade) vem do settings MENSAL de cada parque
## (monthlyReportSettings_<parque>.R) -- os mesmos valores dos relatorios mensais. Aqui ficam so' os literais desta analise.
##

## Parques a comparar (cada um tem de ter inputs/monthlyReportSettings_<parque>.R), pela ordem das cores/legendas
activation_farms <- c("BSH", "DGY")

## Leitura dos ficheiros BRUTOS: FALSE = usa a CACHE em disco (cache/<parque>/*.fst) e NAO ve ficheiros novos na
## pasta de dados; TRUE = relê os ficheiros brutos desse dataset, em TODOS os parques acima, e regrava a cache (partilhada
## com os relatorios mensais e anual). Depois de descarregar ficheiros novos, pôr TRUE no dataset correspondente para UMA
## corrida e voltar a FALSE. (Valores escritos aqui: este ficheiro manda sempre.)
force_reread_curtailments <- FALSE   # ficheiros Curtailments_...
force_reread_scada        <- FALSE   # ficheiros SCADA_...
force_reread_tracks       <- FALSE   # ficheiros TrackReport_...

## Periodo da analise (datas locais do parque, inclusivo): editar aqui (ex: alargar a janeiro quando houver dados)
activation_ini_date <- "2026-07-01"
activation_end_date <- "2026-11-30"

## Semanas com menos de N ordens: pontos ocos nos graficos (mediana instavel); nao ha' exclusao de dados
activation_min_n <- 10

## Banda: intervalo interquartil das ordens da semana (medianas) e intervalo de Wilson de 95% (% de ordens criticas)
activation_show_band <- TRUE

## Equipa que assina o relatorio
activation_team <- "Paulo Cardoso; Sandra Rodrigues"
