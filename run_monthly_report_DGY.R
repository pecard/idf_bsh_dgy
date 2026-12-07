##
## Atalho para correr o relatorio mensal (IDF_monthly_report.R) para o
## parque Dzhankeldy (DGY) -- mesmo IDF_monthly_report.R do parque Bash
## (BSH), so' com monthly_settings_file apontado para
## monthlyReportSettings_DGY.R (ver comentario em IDF_monthly_report.R,
## "SETTINGS"). NAO ha um IDF_monthly_report_DGY.R separado -- os dois
## parques partilham o mesmo script de relatorio, parametrizado por qual
## ficheiro de settings e' sourced primeiro (mesma ideia de
## run_annual_analysis_DGY.R para IDF_analysis.R).
##
## Uso: editar report_month/force_reread_cache_monthly abaixo e dar
## Source A ESTE FICHEIRO (Ctrl+Shift+S no RStudio, ou
## source("run_monthly_report_DGY.R") na consola).
##
## Mesma razao de ser do run_monthly_report_BSH.R (ver esse ficheiro) para nao
## colocar isto dentro de IDF_monthly_report.R -- este e' um LANCADOR
## SEPARADO, nunca chamado a partir de dentro do proprio IDF_monthly_report.R.
##
## NUNCA copiar as linhas abaixo para dentro de IDF_monthly_report.R.
##

monthly_settings_file <- "monthlyReportSettings_DGY.R"

report_month <- "2026-08"

## Deixar FALSE na maioria das corridas -- so' mudar para TRUE na 1a corrida
## a seguir a descarregar dados novos, para forcar a releitura dos
## ficheiros brutos e regravar a cache com o conteudo atualizado (ver
## comentario em IDF_monthly_report.R, secção "0. Import data"). Voltar a
## FALSE depois dessa corrida -- deixar TRUE religa sempre os ficheiros
## brutos, mais lento sem necessidade. Cache do DGY fica em cache/DGY/ (nao
## colide com a cache/BSH/ do outro parque -- ver farm_code,
## monthlyReportSettings_DGY.R).
force_reread_cache_monthly <- F

## Flags por dataset -- por omissao SEGUEM force_reread_cache_monthly (acima): TRUE relê os 4 datasets
## dos ficheiros brutos, FALSE usa a cache dos 4. Para reler SO' um dataset (os outros 3 pela cache),
## deixar force_reread_cache_monthly <- F e por TRUE so' a linha desse dataset.
## ATENCAO: escrever aqui FALSE/TRUE literal (em vez de force_reread_cache_monthly) faz essa linha
## ganhar sempre sobre force_reread_cache_monthly -- com os 4 em FALSE, force_reread_cache_monthly <- T
## nao relia nada (IDF_monthly_report.R so' herda o valor global quando a flag do dataset nao existe).

force_reread_curtailments <- force_reread_cache_monthly
force_reread_tracks       <- force_reread_cache_monthly
force_reread_scada        <- force_reread_cache_monthly
force_reread_heartbeats   <- force_reread_cache_monthly

## TRUE por omissao (gera o .docx final). Mudar para FALSE quando estas so'
## a testar/depurar uma secção e queres inspecionar as tabelas/objetos
## diretamente no ambiente ou nos xlsx de anexo, sem esperar pelo
## rmarkdown::render() (o passo mais lento).
generate_report <- TRUE

source("IDF_monthly_report.R")
