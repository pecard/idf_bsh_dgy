##
## Evolucao semanal da resposta a curtailments -- parque DGY (ver run_response_trend.R)
## Periodo e limiares: inputs/responseTrendSettings.R
##
trend_farm_settings_file <- "monthlyReportSettings_DGY.R"

## Leitura dos ficheiros BRUTOS: FALSE = usa a cache em disco (cache/DGY/) e NAO ve ficheiros novos; TRUE = relê dos
## brutos e regrava a cache. Depois de descarregar ficheiros novos de um dataset, pôr TRUE nesse dataset (e voltar a
## FALSE nas corridas seguintes). A cache e' partilhada com os relatorios mensais/anual do mesmo parque.
force_reread_cache <- FALSE                            # omissao das duas linhas seguintes
force_reread_curtailments <- force_reread_cache        # curtailments (ficheiros Curtailments_...)
force_reread_scada        <- force_reread_cache        # SCADA (ficheiros SCADA_...)
# Ex: so' SCADA novo (julho): force_reread_scada <- TRUE

source("run_response_trend.R")
