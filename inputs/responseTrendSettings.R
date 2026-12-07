##
## Settings -- evolucao SEMANAL da resposta a curtailments (latencia e tempo ate' um limiar de RPM)
## run_response_trend.R
##
## Os parametros de leitura (pastas, padroes dos ficheiros, fuso) e de calculo (queda de RPM da
## latencia, tolerancia do RPM no start, buffer da janela de procura, cut-in, turbinas) vem do
## settings MENSAL do parque (trend_farm_settings_file) -- os mesmos valores dos relatorios
## mensais, para os numeros serem comparaveis. Aqui ficam so' os literais desta analise.
##

## Parque: settings mensal do parque (ver run_response_trend_BSH.R / run_response_trend_DGY.R, que
## o definem antes de dar Source; este valor e' a omissao)
if (!exists("trend_farm_settings_file")) trend_farm_settings_file <- "monthlyReportSettings_BSH.R"

## Periodo da analise (datas locais do parque, inclusivo): editar aqui
trend_ini_date <- "2026-07-01"
trend_end_date <- "2026-11-30"

## Limiar(es) de RPM do tempo ate' parar. 2 primeiro; para incluir 1 e 0: c(2, 1, 0)
## (0 rpm raramente e' atingido: espera-se muitas ordens sem valor nesse limiar)
trend_thresholds <- 2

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
