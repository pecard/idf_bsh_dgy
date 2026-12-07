##
## Evolucao semanal da resposta a curtailments -- parque BSH (ver run_response_trend.R)
## Periodo e limiares: inputs/responseTrendSettings.R
##
trend_farm_settings_file <- "monthlyReportSettings_BSH.R"
# force_reread_cache <- TRUE   # so' depois de descarregar dados novos (relê curtailments e SCADA dos brutos)
source("run_response_trend.R")
