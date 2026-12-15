## ----------- HEADER -----------
##**********************************************
##
##   Identiflight (IDF) data analysis -- MONTHLY REPORT
##
##**********************************************
##
## Reusa os mesmos modulos R/*.R de IDF_analysis.R, mas restringe a analise
## a 1 mes de calendario (report_month, abaixo) e a um subconjunto de
## seccoes -- ver inputs/monthlyReportSettings_BSH.R/_DGY.R para a lista completa e a
## justificacao de cada exclusao (fatality investigation, coverage 3D,
## curtailment removal risk, turbine clustering, etc. ficam fora deste
## relatorio).
##
## Le os MESMOS 4 datasets em cache (cache/*.fst) que IDF_analysis.R --
## correr IDF_analysis.R pelo menos 1 vez antes (ou definir
## force_reread_cache_monthly = TRUE abaixo depois de descarregar dados
## novos) para a cache existir.
##
## Property of Bioinsight, Lda.
## Reproduction or sharing of any part of this
## script is prohibited without explicit permission.
##
##**********************************************


#coment this line for debug!!!
options(error = function() message("Skipping failed step"))

##
## PACKAGES ----
##

## Subconjunto do IDF_analysis.R -- este script nao usa terra/RANN/plotly/
## cluster (coverage 3D e turbine clustering ficam fora do relatorio
## mensal); sf e' usado so' para localizar as turbinas no plot espacial de
## disponibilidade (secção 1). NAO usa officedown/officer -- uma tentativa
## anterior de tornar a tabela 7.1 landscape via officedown::block_section
## saiu com um bug (aplicava landscape a TODO o conteudo anterior, nao so' a
## 7.1); revertido para rmarkdown::word_document simples, documento inteiro
## em A4 vertical, tabelas largas resolvidas por colunas mais estreitas em
## vez de mudar a orientacao da pagina (ver report/monthly_report_template.rmd).
packages <- c('purrr', 'rstudioapi',
              'tidyverse', 'lubridate', 'ggplot2',
              'scales', 'readxl', 'janitor', 'sf',
              'flextable', 'systemfonts',
              'openxlsx', 'writexl', 'rmarkdown',
              'data.table', 'suncalc',
              'fst', 'zip',
              'svDialogs') # prompt do nome (check_username(), scripts/check_username.R) -- so' usado via svDialogs:: direto, sem isto aqui falhava com "there is no package called 'svDialogs'" (erro real, 2026-09, apos actualizar o R -- biblioteca de pacotes reiniciada, este era o unico sem guarda de auto-instalacao)

for (p in packages) {
  if (!require(p, character.only = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}


##
## SETTINGS ----
##

## report_month: mes a processar (formato "YYYY-MM"). Editar o valor por
## omissao abaixo antes de correr (Source) -- OU definir report_month antes
## de dar source a este ficheiro (consola, ou run_monthly_report_BSH.R na raiz
## do projeto), o que tem sempre prioridade sobre o valor por omissao.
##
## NUNCA colocar aqui "source(\"IDF_monthly_report.R\")" -- isso faz este
## ficheiro chamar-se A SI PROPRIO a meio da sua propria execucao, o que
## recursa infinitamente ate um erro confuso tipo "node stack overflow"
## (ja aconteceu 2x, 2026-08). Quem quer que tenha invocado este ficheiro
## (consola, botao "Source" do RStudio, run_monthly_report_BSH.R, etc.) ja
## continua sozinho para as linhas seguintes depois desta -- nunca e'
## preciso nem seguro dar source() a este ficheiro a partir de dentro dele
## proprio.
if (!exists("report_month")) {
  report_month <- "2026-08"  ## <<< editar aqui o mes a processar, ex: "2026-08"
}

## rstudioapi::getActiveDocumentContext()$path so' resolve de forma fiavel
## quando o codigo corre via "Source" ou um source("...") explicito escrito
## na consola -- selecionar TODO o ficheiro (Ctrl+A) e correr como bloco
## envia o texto para a consola sem passar por source(), e o path devolvido
## pode vir vazio. dirname("") ainda daria "." (inofensivo), mas nalguns
## casos o path vem mesmo NULL/vazio de outra forma e faz o setwd() abaixo
## falhar com "cannot change working directory" -- como esse erro acontece
## ja dentro do source() que carrega este ficheiro, e options(error=...)
## acima nao intercepta localmente, um erro aqui aborta o resto do script
## INTEIRO (nao so' esta linha) -- por isso o try/aviso, em vez de deixar
## falhar: correr via source("IDF_monthly_report.R") escrito na consola
## continua a ser a forma recomendada (ver comentario acima), mas um Ctrl+A
## acidental agora so' avisa e continua com a working directory atual, em
## vez de abortar tudo silenciosamente.
tryCatch({
  active_doc_path <- rstudioapi::getActiveDocumentContext()$path
  if (isTRUE(nzchar(active_doc_path))) setwd(dirname(active_doc_path))
}, error = function(e) {
  message(sprintf(
    "Aviso: nao foi possivel mudar para a pasta do script via rstudioapi (%s) -- a usar a working directory atual: %s",
    conditionMessage(e), getwd()
  ))
})

folder_input  <- "inputs"
dir.create(folder_input, showWarnings = FALSE, recursive = TRUE)

folder_script <- "scripts\\"
Rfiles <- list.files(folder_script, pattern = '.R', full.names = TRUE)
lapply(Rfiles, function(x) source(x))

## Alterar para o ficheiro de settings do parque a reportar (ex:
## "monthlyReportSettings_BSH.R", "monthlyReportSettings_DGY.R"). Definir
## monthly_settings_file ANTES de dar source a este script (ver
## run_monthly_report_BSH.R/run_monthly_report_DGY.R) para escolher o parque
## sem duplicar este ficheiro -- BSH continua a omissao se nao for definido
## antes, mesmo padrao de project_settings_file em IDF_analysis.R.
if (!exists("monthly_settings_file")) monthly_settings_file <- "monthlyReportSettings_BSH.R"
source(file.path(folder_input, monthly_settings_file))

## folder_output/cache SO' podem ser definidos DEPOIS do settings file
## acima (precisam de farm_code, para nao colidir entre parques) -- mesma
## razao de IDF_analysis.R (ver o comentario la', "folder_output/cache SO'
## podem ser definidos DEPOIS..."). Sem isto, BSH e DGY partilhavam a mesma
## pasta outputs/monthly/<report_month>/ e cache/*.fst.
farm_code     <- if (exists("farm_code")) farm_code else "default"
folder_output <- file.path("outputs", "monthly", farm_code, report_month)
dir.create(folder_output, showWarnings = FALSE, recursive = TRUE)


##
## QUALITY STANDARDS ----
##

## monthly_username (opcional): nome a usar sem abrir o dialogo de check_username() -- util
## ao correr varios relatorios seguidos (run_monthly_reports_batch.R define-o uma vez)
username <- if (exists("monthly_username")) monthly_username else check_username()

## Versao do codigo que gerou este relatorio especifico -- rastreabilidade:
## se num mes seguinte ajustarmos conteudo/formula, isto identifica
## exatamente que commit (e se havia alteracoes locais nao commitadas)
## produziu CADA relatorio ja emitido. "unknown" so' se este nao for um
## checkout git ou o git nao estiver disponivel (ex: maquina sem git
## instalado) -- nunca aborta o relatorio por causa disto.
get_code_version <- function() {
  run_git <- function(args) {
    tryCatch(system2("git", args, stdout = TRUE, stderr = FALSE), error = function(e) character(0))
  }
  # --format=%h (%ci) num so' argumento (espaco + parenteses) e' interpretado
  # pela shell como 2 argumentos separados em alguns sistemas (ex: Windows),
  # partindo o argumento a meio e devolvendo status 128 do git -- 2 chamadas
  # com formatos de 1 so' token (sem espacos/parenteses) evita o problema
  hash <- run_git(c("log", "-1", "--format=%h"))
  if (length(hash) == 0L || !nzchar(hash[1])) {
    return("unknown (not a git checkout, or git unavailable)")
  }
  commit_date <- run_git(c("log", "-1", "--format=%ci"))
  dirty <- length(run_git(c("status", "--porcelain"))) > 0L
  out <- if (length(commit_date) > 0L && nzchar(commit_date[1])) {
    sprintf("%s (%s)", hash[1], commit_date[1])
  } else {
    hash[1]
  }
  # alteracoes locais nao commitadas: so' aviso na consola -- a versao impressa no relatorio
  # mostra apenas o commit (pedido do Paulo, 2026-12)
  if (dirty) message("Aviso: ha alteracoes locais nao commitadas -- a versao do codigo indicada no relatorio refere so' o ultimo commit.")
  out
}
code_version <- get_code_version()

sink(file.path(folder_output, "R_analysis_info.txt"))
cat(paste0('Analysis technician: ', username, '\n'))
cat(paste0('Analysis date: ', format(Sys.time(), "%Y-%m-%d"), '\n'))
cat(paste0('Report month: ', report_month, '\n'))
cat(paste0('Code version: ', code_version, '\n'))
sink()


##
## ANALYSIS ----
##

##
## 0. Import data (le a MESMA cache que IDF_analysis.R) ----
##

source("R/write_utils.R")
source("R/read_utils.R")
source("R/read_tracks.R")
source("R/read_curtailments.R")
source("R/read_scada.R")
source("R/read_heartbeats.R")
source("R/data_cache.R")

databases_dirs <- unique(c(databases_dir, if (exists("databases_dir_alt")) databases_dir_alt))

## farm_code -- mesma pasta cache/<farm_code>/ que IDF_analysis.R usa para
## este parque (ver farm_code acima e a nota em IDF_analysis.R,
## "folder_output/cache SO' podem ser definidos DEPOIS..."). Corrigido
## 2026-08, ao ligar o DGY: este ficheiro lia de "cache/" (raiz), mas
## IDF_analysis.R escreve para "cache/<farm_code>/" desde a introducao de
## farm_code -- o relatorio mensal nunca encontrava essa cache (bug real,
## so' invisivel enquanto so' existia o Bash e a 1a leitura de sempre desta
## sessao acabava por reler os brutos de qualquer forma), contrariando a
## nota no topo deste ficheiro ("Le os MESMOS 4 datasets em cache").
folder_cache <- file.path("cache", farm_code)

## force_reread_cache_monthly: FALSE (por omissao) reutiliza a cache
## existente sem reler os ficheiros brutos -- rapido, mas NAO deteta
## ficheiros novos (ex: SCADA de turbinas recem-descarregadas) sozinho,
## porque so' olha para o cache_file existir ou nao (ver
## load_or_read_cache(), R/data_cache.R), nunca para o conteudo da pasta de
## dados. Definir TRUE (aqui, na consola, ou em run_monthly_report_BSH.R --
## tem sempre prioridade sobre este valor por omissao) so' na 1a corrida
## depois de descarregar dados novos, para forcar a releitura e regravar a
## cache com o conteudo atualizado -- a cache e' partilhada com
## IDF_analysis.R, por isso essa releitura tambem beneficia esse script.
if (!exists("force_reread_cache_monthly")) force_reread_cache_monthly <- T

## Flags por dataset -- por omissao seguem force_reread_cache_monthly acima
## (o comportamento de sempre: FALSE reutiliza os 4, TRUE relê os 4), mas
## cada uma pode ser definida individualmente (na consola, antes de correr
## este script) para relê SO' esse dataset sem tocar nos outros 3 -- util
## quando so' uma fonte tem ficheiros novos/corrigidos (ex: um erro de
## leitura nas curtailments) e reler tracks/SCADA tambem (milhoes de
## linhas) seria so' tempo perdido. Ex:
##   force_reread_cache_monthly <- FALSE # os outros 3 ficam em cache
##   force_reread_curtailments <- TRUE   # so' este relê
if (!exists("force_reread_tracks"))       force_reread_tracks       <- force_reread_cache_monthly
if (!exists("force_reread_curtailments")) force_reread_curtailments <- force_reread_cache_monthly
if (!exists("force_reread_scada"))        force_reread_scada        <- force_reread_cache_monthly
if (!exists("force_reread_heartbeats"))   force_reread_heartbeats   <- force_reread_cache_monthly

## generate_report: TRUE por omissao -- mesmo padrao de
## force_reread_cache_monthly acima (so' definir FALSE na consola, antes de
## correr este script) para saltar a geracao do .docx final (mais lenta,
## rmarkdown::render()) quando estas so' a testar/depurar uma secção e
## queres inspecionar as tabelas/objetos diretamente no ambiente ou nos
## xlsx de anexo, sem esperar pelo relatorio completo.
if (!exists("generate_report")) generate_report <- TRUE

## GUARDA contra dados de OUTRO parque em memoria: reuse_or_load_cache() abaixo reutiliza
## track_dt_unfilt/... se ja existirem na sessao, sem saber de que parque sao -- correr o
## relatorio do BSH e a seguir o do DGY na mesma sessao R (ou depois de IDF_analysis.R de outro
## parque) usaria os dados do parque errado. .monthly_cache_farm regista o parque dos objetos
## carregados por ESTE script; se for diferente de farm_code (ou nao existir, ou seja, os
## objetos vieram de outra origem), descartam-se e voltam a ser lidos da cache em disco
## (cache/<farm_code>/, rapido). Varios meses SEGUIDOS do mesmo parque continuam a reutilizar
## a memoria, como antes.
if (!identical(get0(".monthly_cache_farm", envir = globalenv()), farm_code)) {
  stale <- intersect(c("track_dt_unfilt", "curtl_dt_unfilt", "scada_dt_unfilt", "heartb_dt_unfilt"), ls(envir = globalenv()))
  if (length(stale) > 0L) {
    message(sprintf("Dados em memoria de outro parque/origem descartados (%s) -- a ler de cache/%s/.", paste(stale, collapse = ", "), farm_code))
    rm(list = stale, envir = globalenv())
  }
}

## reuse_or_load_cache() (R/data_cache.R): se estes objetos ja estiverem em
## memoria de uma corrida anterior NA MESMA sessao R (ex: gerar o relatorio
## para varios meses seguidos sem reiniciar o R), reutiliza-os sem tocar no
## disco -- nao dependem do report_month, so' a filtragem por mes (abaixo)
## e' que muda a cada corrida. force_reread_<dataset> = TRUE ignora sempre
## a memoria e vai ao disco/ficheiros brutos para ESSE dataset -- ver flags
## por dataset acima.
track_dt_unfilt <- reuse_or_load_cache(
  if (exists("track_dt_unfilt")) track_dt_unfilt else NULL,
  "track_dt_unfilt", file.path(folder_cache, "track_dt_unfilt.fst"),
  function() read_tracks_data(databases_dirs, trackreport_pattern, tz = proj_timezone, farm_pattern = if (exists("farm_pattern")) farm_pattern else NULL),
  force_reread = force_reread_tracks, tz = proj_timezone
)
curtl_dt_unfilt <- reuse_or_load_cache(
  if (exists("curtl_dt_unfilt")) curtl_dt_unfilt else NULL,
  "curtl_dt_unfilt", file.path(folder_cache, "curtl_dt_unfilt.fst"),
  function() read_curtailments_data(databases_dirs, curtailments_pattern, tz = proj_timezone, farm_pattern = if (exists("farm_pattern")) farm_pattern else NULL),
  force_reread = force_reread_curtailments, tz = proj_timezone
)
scada_dt_unfilt <- reuse_or_load_cache(
  if (exists("scada_dt_unfilt")) scada_dt_unfilt else NULL,
  "scada_dt_unfilt", file.path(folder_cache, "scada_dt_unfilt.fst"),
  function() read_scada_data(databases_dirs, scada_pattern, tz = proj_timezone, farm_pattern = if (exists("farm_pattern")) farm_pattern else NULL),
  force_reread = force_reread_scada, tz = proj_timezone
)
heartb_dt_unfilt <- reuse_or_load_cache(
  if (exists("heartb_dt_unfilt")) heartb_dt_unfilt else NULL,
  "heartb_dt_unfilt", file.path(folder_cache, "heartb_dt_unfilt.fst"),
  function() read_heartbeats_data(databases_dirs, heartbeats_pattern, tz = proj_timezone, farm_pattern = if (exists("farm_pattern")) farm_pattern else NULL),
  force_reread = force_reread_heartbeats, tz = proj_timezone
)

assign(".monthly_cache_farm", farm_code, envir = globalenv())   # ver GUARDA acima

## Localizacao das turbinas + matriz manual turbina<->IDF -- so' para o plot
## espacial de disponibilidade (secção 1); nenhuma outra seccao do relatorio
## mensal precisa do shapefile ou da matriz
wtg <- sf::read_sf(file.path(folder_input, wtg_filename))
wtg <- sf::st_transform(wtg, crs_projection_plannar)

## IDs de turbina no shapefile (InternalNa) nao tem zero a esquerda para 1-9
## ("BSH1".."BSH9"), enquanto a matriz manual turbina<->IDF (e todos os
## outros datasets do projeto -- curtailments, SCADA, tracks) usam sempre 2
## digitos ("BSH01".."BSH09") -- por isso essas 9 turbinas nunca faziam
## match em join_availability_to_turbine() (R/availability_daylight.R),
## ficando "sem unidade IDF primaria" no aviso/plot espacial quando na
## realidade tem, so' que o merge falhava pela diferenca de formato
## (confirmado pelo Paulo comparando sort(unique(wtg$InternalNa)) com
## sort(unique(turbine_idf_manual_dt[["Turbine ID"]])), 2026-08). Normaliza
## so' aqui -- InternalNa nao e' usado em mais nenhuma secção do relatorio
## mensal (ver comentario acima). wtg_source_id_col: mesma logica de
## IDF_analysis.R (secção "0. Import data") -- "InternalNa" por omissao
## (Bash), "Name" para o DGY (DZH_Turbines_Sergey_20250401_UTM.shp so' tem
## essa coluna, sem InternalNa).
wtg_source_id_col <- if (exists("wtg_source_id_col")) wtg_source_id_col else "InternalNa"
wtg$InternalNa <- {
  raw_id <- wtg[[wtg_source_id_col]]
  m <- regmatches(raw_id, regexec("^([A-Za-z]+)([0-9]+)$", raw_id))
  vapply(seq_along(raw_id), function(i) {
    g <- m[[i]]
    if (length(g) < 3) return(raw_id[i])
    paste0(g[2], sprintf("%02d", as.integer(g[3])))
  }, character(1))
}

turbine_idf_matrix_file <- file.path(folder_input, turbine_idf_matrix_filename)
if (file.exists(turbine_idf_matrix_file)) {
  turbine_idf_manual_dt <- readxl::read_xlsx(turbine_idf_matrix_file)
} else {
  message("Matriz turbina<->IDF nao disponivel -- plot espacial de disponibilidade (secção 1) sera saltado.")
  turbine_idf_manual_dt <- NULL
}


##
## 0. Filter data for the report month (ini/end vem de monthlyReportSettings_BSH.R/_DGY.R) ----
##

# tz = proj_timezone -- sem isto, as.Date() converte para UTC e, para um fuso
# positivo (Asia/Samarkand, UTC+5), report_start fica 1 dia ATRAS da meia-noite
# local (ex: 2026-08-01 00:00 local -> 2026-07-31)
report_start <- as.Date(ini, tz = proj_timezone)
report_end   <- as.Date(end, tz = proj_timezone)

scada_dt <- scada_dt_unfilt # NAO FILTRAR -- mesma logica de IDF_analysis.R

## Todos os filtros de data abaixo usam a MESMA sintaxe (data.table `[...]`,
## nao dplyr::filter()) e as MESMAS 2 variaveis auxiliares (filter_ini/
## filter_end), nunca `ini`/`end` diretamente dentro de um `DT[...]` --
## curtl_dt_unfilt TEM uma coluna chamada "end" (fim do proprio curtailment,
## ver R/read_curtailments.R), e dentro de DT[...] nomes de coluna tomam
## precedencia sobre variaveis do ambiente com o mesmo nome. Usar `ini`/`end`
## bare dentro do filtro de curtl_dt_unfilt fazia "start <= end" comparar
## com a COLUNA end (sempre >= o seu proprio start -- quase sempre TRUE),
## nao com o limite do periodo do relatorio -- bug real, encontrado 2026-08
## via monthly_data_summary_dt a mostrar Curtailments date_to muito alem do
## mes do relatorio. filter_ini/filter_end nao colidem com nenhuma coluna
## de curtl_dt_unfilt/track_dt_unfilt/heartb_dt_unfilt, nem com
## report_start/report_end (Date, definidos acima, usados em nomes de
## ficheiro) -- usados por omissao em TODOS os filtros, mesmo nos que hoje
## nao tem risco de colisao, para nao depender de confirmar caso a caso.
filter_ini <- ini
filter_end <- end

curtl_dt <- as.data.table(curtl_dt_unfilt)[start >= filter_ini & start <= filter_end]

track_dt <- as.data.table(track_dt_unfilt)[timestamp >= filter_ini & timestamp <= filter_end]
# count (nº de pontos por track) recalculado so' para o mes do relatorio --
# mesma correcao de IDF_analysis.R (0. Filter data), ver R/read_tracks.R
track_dt[, count := .N, by = track_id]

## Sem filtro por unidade IDF -- ao contrario de IDF_analysis.R
## (heartbeat_idf_units, um subconjunto historico com cobertura parcial), o
## relatorio mensal quer a disponibilidade de TODAS as unidades (heartbeats
## disponiveis para as 79 turbinas)
heartb_dt <- as.data.table(heartb_dt_unfilt)[timestamp >= filter_ini & timestamp <= filter_end]

# janela de SCADA disponivel para este mes -- interseccao entre a janela fixa
# de disponibilidade de SCADA (scada_ini/scada_end, monthlyReportSettings_BSH.R/_DGY.R)
# e o mes do relatorio, para nao incluir historico fora do mes nem assumir
# SCADA antes de scada_ini
scada_ini_monthly <- max(scada_ini, ini)
scada_end_monthly <- min(scada_end, end)


##
## 0. Data extent / quantities table (tabela inicial de quantidades e janela temporal) ----
##

source("R/dataset_summary.R")

monthly_data_summary_dt <- summarise_dataset_extent(list(
  Tracks       = list(dt = track_dt,  date_col = "timestamp"),
  Curtailments = list(dt = curtl_dt,  date_col = "start"),
  SCADA        = list(dt = scada_dt[datetime >= scada_ini_monthly & datetime <= scada_end_monthly], date_col = "datetime"),
  Heartbeats   = list(dt = heartb_dt, date_col = "timestamp")
))

write_xlsx_local(
  list(Monthly_data_summary = monthly_data_summary_dt),
  file.path(folder_output, sprintf("data_summary_%s.xlsx", report_month))
)


##
## 0b. Temporal coverage of the 4 main datasets (gaps WITHIN the month) ----
##
## Complementa a tabela acima -- essa so' da min/max/n_rows (nao mostra SE ha
## dias sem dados dentro do periodo); este plot torna as lacunas visiveis
## dia a dia. Ver R/data_coverage.R (ja usado, de forma mais detalhada por
## turbina/unidade IDF, em IDF_analysis.R).
##

source("R/data_coverage.R")

# scada_dt NAO e' filtrado por ini/end (ver "0. Filter data", acima) -- copia
# local so' para este plot, na mesma janela SCADA-disponivel-x-mes usada na
# tabela de quantidades acima (scada_ini_monthly/scada_end_monthly)
scada_dt_month <- scada_dt[datetime >= scada_ini_monthly & datetime <= scada_end_monthly]

monthly_coverage_summary_dt <- data_coverage_summary(track_dt, curtl_dt, scada_dt_month, heartb_dt)

## Cobertura de SCADA POR TURBINA, com categoria (scada_coverage_by_turbine(),
## R/data_coverage.R) -- a linha "SCADA" de monthly_coverage_summary_dt
## acima (e do plot mais abaixo) e' uma UNICA faixa agregada para o parque
## inteiro; como o SCADA e' descarregado turbina a turbina, essa faixa
## agregada nao mostra se turbinas individuais tem periodos de recolha
## diferentes dentro do mes -- pedido do Paulo, 2026-09, apos o relatorio
## do BSH mostrar essa faixa a parecer parar a meio do mes (na realidade
## um scada_end desatualizado, ja corrigido em userSettings_BSH.R/
## monthlyReportSettings_BSH.R -- ver o comentario la'). all_turbines =
## resolve_turbinas_scada("all", scada_dt) -- "alguma vez equipadas com
## SCADA" em TODO o historico do projeto (scada_dt aqui ainda e' o
## scada_dt_unfilt completo, nao filtrado -- ver secção "0. Filter data"),
## nao so' as turbinas com leitura NESTE mes, para uma turbina que ficou
## sem NENHUM dado este mes tambem aparecer, categoria "No SCADA this month".
scada_all_turbines <- resolve_turbinas_scada("all", scada_dt)
scada_presence_by_turbine_dt <- daily_presence_by_turbine(scada_dt_month, "datetime", "turbinelabel", "SCADA")
scada_coverage_by_turbine_dt <- scada_coverage_by_turbine(
  scada_presence_by_turbine_dt, scada_all_turbines,
  period_start = as.Date(scada_ini_monthly), period_end = as.Date(scada_end_monthly)
)
scada_coverage_category_summary_dt <- scada_coverage_by_turbine_dt[, .(n_turbines = .N), by = category]
setorder(scada_coverage_category_summary_dt, category)

write_xlsx_local(
  list(
    Coverage_summary   = monthly_coverage_summary_dt,
    SCADA_by_turbine   = scada_coverage_by_turbine_dt
  ),
  file.path(folder_output, sprintf("data_coverage_%s.xlsx", report_month))
)

monthly_coverage_calendar_dt <- data_coverage_calendar(track_dt, curtl_dt, scada_dt_month, heartb_dt)

# breaks finos (o periodo e' so' 1 mes, "1 month" -- o default da funcao,
# pensado para o historico completo -- deixaria o eixo x com 1 unica marca)
p_monthly_coverage <- plot_data_coverage(monthly_coverage_calendar_dt, date_breaks = "2 days", date_labels = "%d %b")
ggsave(
  file.path(folder_output, sprintf("data_coverage_%s.png", report_month)),
  plot = p_monthly_coverage, width = 15, height = 8, units = "cm", dpi = 300, bg = "white"
)

## Cobertura combinada Curtailments x SCADA, POR TURBINA -- reusa as mesmas
## funcoes ja usadas (de forma identica) em IDF_analysis.R, secção "Data
## coverage: Curtailments vs SCADA". So' vai para outputs/ (annex) -- nao
## e' embutida no corpo do docx (tantas turbinas quantas turbinas_scada
## resolver, facet_wrap ncol=1 fica demasiado alta para uma pagina). O
## texto da secção 1.2 identifica so' as turbinas com sobreposicao
## incompleta (overlap_summary_by_turbine() abaixo).
##
## Restringido as turbinas com leituras SCADA NESTE MES (scada_dt_month) --
## de propósito DIFERENTE de turbinas_scada_resolved (secção 5, "alguma vez
## equipadas com SCADA", em TODO o historico do projeto). Essa resolucao
## "sempre" e' o comportamento certo para decidir que curtailments tentar
## avaliar (secções 5-7, onde queremos ser inclusivos mesmo com leituras
## esparsas nalguns meses) -- mas para ESTE plot mensal, uma turbina cujo
## unico registo SCADA de sempre veio de outro mes (ex: um download pontual
## feito no passado para uma investigacao de incidente especifica, sem
## relacao com este relatorio) so' apareceria aqui com uma faixa SCADA
## inteiramente em branco, sem informacao nenhuma -- ruido, nao sinal (bug
## reportado pelo Paulo com a BSH14, 2026-08).
turbinas_scada_this_month <- sort(unique(scada_dt_month$turbinelabel))

monthly_coverage_overlap_dt <- daily_overlap_by_turbine(
  curtl_dt[turbine %in% turbinas_scada_this_month], "start", "turbine", "Curtailments",
  scada_dt_month, "datetime", "turbinelabel", "SCADA"
)
monthly_coverage_overlap_summary_dt <- overlap_summary_by_turbine(monthly_coverage_overlap_dt, "Curtailments", "SCADA")

write_xlsx_local(
  list(Overlap = monthly_coverage_overlap_dt, Overlap_summary = monthly_coverage_overlap_summary_dt),
  file.path(folder_output, sprintf("data_coverage_turbine_overlap_%s.xlsx", report_month))
)

p_monthly_coverage_overlap <- plot_daily_overlap_by_turbine(
  monthly_coverage_overlap_dt, "Curtailments", "SCADA",
  date_breaks = "2 days", date_labels = "%Y-%m-%d"
)
ggsave(
  file.path(folder_output, sprintf("data_coverage_turbine_overlap_%s.png", report_month)),
  plot = p_monthly_coverage_overlap,
  width = 250, height = max(60, data.table::uniqueN(monthly_coverage_overlap_dt$turbine) * 25),
  units = "mm", dpi = 300, bg = "white", limitsize = FALSE
)

# "Consideradas para analise" = turbinas com ALGUMA leitura de AMBOS os
# lados neste mes (days_a > 0 & days_b > 0) -- excluir aqui as turbinas so'
# com curtailments e ZERO SCADA (a maioria da quinta, turbinas sem SCADA
# instalado) evita a tabela/texto ficarem cheios de 0%/NaN% sem
# significado (pedido do Paulo, 2026-08)
monthly_coverage_considered_dt <- monthly_coverage_overlap_summary_dt[days_a > 0 & days_b > 0]

coverage_considered_turbines_text <- if (nrow(monthly_coverage_considered_dt) == 0L) {
  "none"
} else {
  paste(sort(monthly_coverage_considered_dt$turbine), collapse = ", ")
}

# dentro do universo "considerado" (acima), turbinas com sobreposicao
# incompleta (< 100% num dos dois lados) -- formatado para o texto da
# secção 1.2 do Rmd
monthly_coverage_incomplete_dt <- monthly_coverage_considered_dt[
  pct_a_with_overlap < 100 | pct_b_with_overlap < 100
]
coverage_incomplete_turbines_text <- if (nrow(monthly_coverage_incomplete_dt) == 0L) {
  "none"
} else {
  paste(sprintf(
    "%s (Curtailments %.0f%%, SCADA %.0f%%)",
    monthly_coverage_incomplete_dt$turbine,
    monthly_coverage_incomplete_dt$pct_a_with_overlap,
    monthly_coverage_incomplete_dt$pct_b_with_overlap
  ), collapse = "; ")
}


##
## 1. System availability (heartbeats) ----
##

if (exists("heartb_dt") && isTRUE(run_sections_monthly$system_availability)) {

  source("R/availability_daylight.R")

  daylight_cal <- build_daylight_calendar(ini, end, proj_lat, proj_lon, proj_timezone)

  idf_availability_dt <- daylight_availability(
    heartb_dt, daylight_cal, proj_timezone,
    offline_gap_min  = heartbeat_offline_gap_min,
    online_grace_min = heartbeat_interval_min,
    data_range       = range(heartb_dt_unfilt$timestamp) # cobertura dos dados de heartbeat (todas as unidades)
  )

  idf_availability_summary <- summarise_availability(idf_availability_dt)

  idf_sel <- idf_availability_summary$by_idf[
    order(-offline_mins_total)][seq_len(min(idf_availability_top_n, .N)), idf]

  ## Evidencia offline (curtailment/SCADA durante os intervalos sem
  ## heartbeat) -- classifica cada intervalo offline entre falha de
  ## comunicacao da unidade IDF, turbina operacional sem deteção, ou sem
  ## evidencia (revisao manual), para alimentar o novo calendario
  ## categorico abaixo -- pedido do Paulo, 2026-09 (metodologia completa em
  ## R/offline_curtailment_check.R). turbine_idf_manual_dt (se existir) ja
  ## vem da secção "0. Import data" acima; so' calcula cobertura geometrica
  ## na hora (idf_filename/idf_op_detection_range, monthlyReportSettings_*.R)
  ## se essa matriz nao existir para este parque.
  source("R/turbine_idf_coverage.R")
  source("R/offline_curtailment_check.R")

  if (!is.null(turbine_idf_manual_dt)) {
    offline_evidence_turbines_res <- resolve_idf_turbines(turbine_idf_manual_dt = turbine_idf_manual_dt)
  } else {
    idf_sf_offline_evidence <- sf::read_sf(file.path(folder_input, idf_filename))
    idf_sf_offline_evidence <- sf::st_transform(idf_sf_offline_evidence, crs_projection_plannar)
    idf_sf_offline_evidence$imaging_he <- idf_sf_offline_evidence[[if (exists("idf_source_id_col")) idf_source_id_col else "imaging_he"]]
    offline_evidence_turbines_res <- resolve_idf_turbines(
      wtg = wtg, idf_sf = idf_sf_offline_evidence, buffer_m = idf_op_detection_range,
      wtg_id_col = "InternalNa", idf_id_col = "imaging_he"
    )
  }

  # period: tempo antes do 1.o / depois do ultimo heartbeat de cada unidade tambem conta (ver R/availability_daylight.R)
  offline_dt <- compute_offline_intervals(
    heartb_dt, offline_gap_min = heartbeat_offline_gap_min, online_grace_min = heartbeat_interval_min,
    period = c(as.POSIXct(paste(as.Date(ini, tz = proj_timezone), "00:00:00"), tz = proj_timezone),
               as.POSIXct(paste(as.Date(end, tz = proj_timezone) + 1, "00:00:00"), tz = proj_timezone)),
    data_range = range(heartb_dt_unfilt$timestamp)
  )
  # so' a porcao DIURNA de cada gap -- clip_offline_intervals_to_daylight(),
  # R/availability_daylight.R -- para o total classificado (curtailment/
  # SCADA) nunca poder exceder offline_mins_total (sempre so' diurno,
  # summarise_availability()); sem isto, um gap que atravessa a noite era
  # avaliado por inteiro, dando net_offline_pct negativo em
  # summarise_net_availability() (caso real, BSH 2026-09).
  offline_dt_daylight <- clip_offline_intervals_to_daylight(offline_dt, daylight_cal, proj_timezone)
  offline_curtl_checked_dt <- check_offline_curtailment_overlap(offline_dt_daylight, curtl_dt, offline_evidence_turbines_res$idf_turbines_dt, track_dt = track_dt)
  offline_scada_checked_dt <- check_offline_scada_presence(offline_dt_daylight, scada_dt, offline_evidence_turbines_res$idf_turbines_dt)
  offline_evidence_dt      <- classify_offline_evidence(offline_curtl_checked_dt, offline_scada_checked_dt)
  offline_evidence_summary <- summarise_offline_evidence(offline_evidence_dt)

  # Numeros farm-wide raw/net/sem-evidencia (secção 2.3.1, Unavailability
  # Summary) -- calculados aqui (nao so' mais abaixo, na secção "Technical
  # Summary") para poderem ir tambem para o xlsx de anexo desta secção,
  # pedido do Paulo, 2026-09 (a tabela do corpo do relatorio nao tinha
  # nenhum xlsx correspondente ate' agora).
  source("R/monthly_technical_summary.R")
  availability_overall     <- summarise_availability_overall(idf_availability_summary$by_idf)
  net_availability_overall <- summarise_net_availability(availability_overall, offline_evidence_summary$overall)

  offline_evidence_sheets <- list(
    All_offline_intervals      = offline_evidence_dt,
    Comm_failure_confirmed     = offline_evidence_dt[classification == "IDF unit communication failure"],
    Operational_no_detection   = offline_evidence_dt[classification == "Turbine operational, no detection"],
    No_evidence_review         = offline_evidence_dt[classification == "No evidence (heartbeat and SCADA both missing)"],
    Summary_by_idf             = offline_evidence_summary$by_idf,
    Summary_overall            = offline_evidence_summary$overall,
    Net_availability_overall   = net_availability_overall
  )
  if (offline_evidence_turbines_res$used_geometric_fallback) {
    offline_evidence_sheets <- c(
      list(Methodology_Note = data.table::data.table(Methodology_Note = OFFLINE_EVIDENCE_SCOPE_NOTE)),
      offline_evidence_sheets
    )
  }
  write_xlsx_local(
    offline_evidence_sheets,
    file.path(folder_output, sprintf("offline_evidence_detail_%s.xlsx", report_month))
  )

  ## Calendario -- substitui plot_availability_calendar() (gradiente
  ## continuo de %) por um "punch card" categorico de slot (data x hora do
  ## dia) -- as 3 categorias de evidencia offline nao cabem num gradiente
  ## continuo -- pedido do Paulo, 2026-09.
  ##
  ## NAO usar report_start aqui -- e' as.Date(ini) SEM tz= (secção "0.
  ## Import data" acima), que para um fuso positivo (Asia/Samarkand, UTC+5)
  ## fica 1 dia ATRAS da meia-noite local (mesmo problema ja documentado em
  ## build_daylight_calendar(), R/availability_daylight.R). daylight_cal foi
  ## construido corretamente a partir de ini/end (tz-aware), por isso um
  ## start_date 1 dia cedo demais nao tem correspondencia nele -- sunrise/
  ## sunset ficam NA nesse dia extra, e o slot_status tambem (dropado pelo
  ## geom_tile() com o aviso "Removed N rows containing missing values").
  ## as.Date(ini, tz=proj_timezone) reproduz a mesma conversao tz-aware.
  offline_evidence_cal_start <- as.Date(ini, tz = proj_timezone)
  n_report_days_monthly <- as.numeric(report_end - offline_evidence_cal_start) + 1

  ## Corpo do relatorio -- so' as availability_cal_body_top_n (5) unidades
  ## com mais tempo offline, NAO idf_sel (top idf_availability_top_n, ex:
  ## 10 no BSH) -- com o novo calendario categorico por slot (em vez do
  ## antigo gradiente de % por dia), cada painel de unidade precisa de
  ## altura suficiente para o eixo de horas (0-24h) ficar legivel; mais do
  ## que ~5 paineis no corpo do docx (altura de pagina fixa) esmaga esse
  ## eixo -- confirmado no BSH, 2026-09 (10 unidades, rotulos do eixo Y
  ## ilegiveis). Um 2o calendario "extended" com idf_sel (todas as top N
  ## configuradas) e' gravado como imagem avulsa, NAO embutida no docx (ver
  ## abaixo) -- pedido do Paulo, 2026-09.
  availability_cal_body_top_n <- 5L
  idf_sel_cal_body <- idf_availability_summary$by_idf[
    order(-offline_mins_total)][seq_len(min(availability_cal_body_top_n, .N)), idf]

  offline_evidence_slots_dt <- offline_evidence_slot_grid(
    daylight_cal, proj_timezone, offline_evidence_cal_start, report_end,
    offline_evidence_dt, idf_sel = idf_sel_cal_body, slot_mins = heartbeat_interval_min
  )
  p_availability_cal <- plot_offline_evidence_slots(
    offline_evidence_slots_dt, slot_mins = heartbeat_interval_min, date_breaks = "2 days"
  )
  ggsave(
    file.path(folder_output, sprintf("idf_availability_calendar_%s.png", report_month)),
    plot = p_availability_cal,
    width = max(180, n_report_days_monthly * 5), height = max(60, length(idf_sel_cal_body) * 40),
    units = "mm", dpi = 300, bg = "white", limitsize = FALSE
  )

  ## Calendario "extended" (anexo, NAO embutido no docx -- so' gravado no
  ## output folder) -- as top idf_availability_top_n unidades (idf_sel,
  ## inalterado), para quem quiser ver alem das 5 do corpo do relatorio.
  ## Sem a limitacao de altura de pagina do docx, mais paineis aqui nao
  ## esmagam o eixo de horas (a imagem cresce em altura em vez de
  ## encolher cada painel). So' vale a pena gravar quando idf_sel tem mais
  ## unidades do que ja' mostradas no corpo -- ex: DGY (so' 4 unidades no
  ## total) nunca precisa desta imagem extra, seria identica ao corpo.
  if (length(idf_sel) > length(idf_sel_cal_body)) {
    availability_cal_extended_filename <- sprintf("idf_availability_calendar_extended_%s.png", report_month)
    offline_evidence_slots_extended_dt <- offline_evidence_slot_grid(
      daylight_cal, proj_timezone, offline_evidence_cal_start, report_end,
      offline_evidence_dt, idf_sel = idf_sel, slot_mins = heartbeat_interval_min
    )
    p_availability_cal_extended <- plot_offline_evidence_slots(
      offline_evidence_slots_extended_dt, slot_mins = heartbeat_interval_min, date_breaks = "2 days"
    )
    ggsave(
      file.path(folder_output, availability_cal_extended_filename),
      plot = p_availability_cal_extended,
      width = max(180, n_report_days_monthly * 5), height = max(60, length(idf_sel) * 40),
      units = "mm", dpi = 300, bg = "white", limitsize = FALSE
    )
  } else {
    availability_cal_extended_filename <- NULL
  }

  p_availability_freq <- plot_availability_frequency(idf_availability_summary$by_idf)
  ggsave(
    file.path(folder_output, sprintf("idf_availability_frequency_%s.png", report_month)),
    plot = p_availability_freq, width = 8, height = 8, units = "cm", dpi = 300, bg = "white"
  )

  write_xlsx_local(
    list(By_idf = idf_availability_summary$by_idf, By_month = idf_availability_summary$by_month),
    file.path(folder_output, sprintf("idf_availability_%s.xlsx", report_month))
  )

  ## 1b. Spatial unavailability -- 1 ponto por turbina (localizacao real),
  ## tamanho/cor = % offline da sua unidade IDF primaria neste mes (ver
  ## R/availability_daylight.R, join_availability_to_turbine()/
  ## plot_availability_spatial()). So' corre se a matriz manual
  ## turbina<->IDF estiver disponivel (ver "0. Import data"). 2 versoes --
  ## raw (monitoring_period_pct, como sempre) e net/confirmada
  ## (net_offline_pct, summarise_net_availability_by_idf(),
  ## R/offline_curtailment_check.R) -- pedido do Paulo, 2026-09, apos notar
  ## que so' a versao raw existia (a mesma distincao ja feita farm-wide na
  ## Unavailability Summary, secção 2.3.1).
  if (!is.null(turbine_idf_manual_dt)) {

    turbine_availability_dt <- join_availability_to_turbine(
      idf_availability_summary$by_idf, wtg, turbine_idf_manual_dt, wtg_id_col = "InternalNa"
    )
    net_availability_by_idf_dt <- summarise_net_availability_by_idf(
      idf_availability_summary$by_idf, offline_evidence_summary$by_idf
    )
    turbine_net_availability_dt <- join_availability_to_turbine(
      net_availability_by_idf_dt, wtg, turbine_idf_manual_dt,
      wtg_id_col = "InternalNa", value_col = "net_offline_pct"
    )

    write_xlsx_local(
      list(
        Turbine_availability     = turbine_availability_dt,
        Turbine_availability_net = turbine_net_availability_dt
      ),
      file.path(folder_output, sprintf("idf_availability_spatial_%s.xlsx", report_month))
    )

    p_availability_spatial <- plot_availability_spatial(turbine_availability_dt)
    ggsave(
      file.path(folder_output, sprintf("idf_availability_spatial_%s.png", report_month)),
      plot = p_availability_spatial, width = 16, height = 10, units = "cm", dpi = 300, bg = "white"
    )

    p_availability_spatial_net <- plot_availability_spatial(
      turbine_net_availability_dt, value_col = "net_offline_pct",
      title = "Spatial distribution of confirmed IDF unavailability by turbine",
      subtitle = "Point size = net (confirmed) % of daylight monitoring period offline -- excludes minutes with confirmed evidence of continued operation; x = no data"
    )
    ggsave(
      file.path(folder_output, sprintf("idf_availability_spatial_net_%s.png", report_month)),
      plot = p_availability_spatial_net, width = 16, height = 10, units = "cm", dpi = 300, bg = "white"
    )

  } else {message("Matriz turbina<->IDF nao disponivel -- 1b (spatial unavailability) saltada nesta ronda.")}

} else {message("heartb_dt nao disponivel ou run_sections_monthly$system_availability = FALSE -- 1 (system availability) saltada nesta ronda.")}


##
## 2. Observed species (riqueza de especies observadas) ----
##

if (exists("track_dt") && isTRUE(run_sections_monthly$observed_species)) {

  source("R/id_transitions.R")

  monthly_richness_dt <- track_species_summary(track_dt)
  monthly_richness_summary <- summarise_species_richness(monthly_richness_dt)

  write_xlsx_local(
    list(
      Track_species_richness = monthly_richness_dt,
      Richness_by_n_species  = monthly_richness_summary$by_n_species,
      Richness_rate          = monthly_richness_summary$rate,
      Richness_entropy       = monthly_richness_summary$entropy
    ),
    file.path(folder_output, sprintf("observed_species_%s.xlsx", report_month))
  )

  p_monthly_richness <- plot_species_richness_hist(monthly_richness_dt)
  ggsave(
    file.path(folder_output, sprintf("observed_species_richness_hist_%s.png", report_month)),
    plot = p_monthly_richness, width = 8, height = 8, units = "cm", dpi = 300, bg = "white"
  )

  p_monthly_entropy <- plot_entropy_hist(monthly_richness_dt)
  ggsave(
    file.path(folder_output, sprintf("observed_species_entropy_hist_%s.png", report_month)),
    plot = p_monthly_entropy, width = 16, height = 10, units = "cm", dpi = 300, bg = "white"
  )

} else {message("track_dt nao disponivel ou run_sections_monthly$observed_species = FALSE -- 2 (observed species) saltada nesta ronda.")}


##
## 3. Curtailments by species ----
##

if (exists("curtl_dt") && isTRUE(run_sections_monthly$curtailment_by_species)) {

  source("R/curtailment_species.R")

  monthly_species_curt_dt <- classify_curtailment_species(curtl_dt, prioritysp, nonprioritysp, othersp)
  monthly_species_curt_by_species_dt <- summarise_curtailment_species(monthly_species_curt_dt)
  monthly_species_curt_by_group_dt   <- summarise_curtailment_species_group(monthly_species_curt_dt)

  if (monthly_species_curt_by_group_dt[species_group == "uncategorized", .N] > 0) {
    message(sprintf(
      "Aviso: %d curtailments com species fora de prioritysp/nonprioritysp/othersp neste mes.",
      monthly_species_curt_by_group_dt[species_group == "uncategorized", n]
    ))
  }

  write_xlsx_local(
    list(
      Curtailments_by_species = monthly_species_curt_by_species_dt,
      Curtailments_by_group   = monthly_species_curt_by_group_dt
    ),
    file.path(folder_output, sprintf("curtailment_species_%s.xlsx", report_month))
  )

} else {message("curtl_dt nao disponivel ou run_sections_monthly$curtailment_by_species = FALSE -- 3 (curtailments by species) saltada nesta ronda.")}


##
## 4. Short-track curtailments ----
##

if (exists("track_dt") && exists("curtl_dt") && isTRUE(run_sections_monthly$short_track_curtailment)) {

  source("R/curtailment_short_track.R")

  monthly_short_track_dt <- classify_short_track_curtailments(
    track_dt, curtl_dt, min_points = shorttrack_min_points, eval_range_m = shorttrack_eval_range
  )
  monthly_short_track_summary_dt <- summarise_short_track_curtailments(track_dt, monthly_short_track_dt, shorttrack_min_points)
  monthly_short_track_by_species_dt <- summarise_short_track_by_species(monthly_short_track_dt, prioritysp)

  write_xlsx_local(
    list(
      Short_track_summary    = monthly_short_track_summary_dt,
      Short_track_by_species = monthly_short_track_by_species_dt,
      Short_track_detail     = monthly_short_track_dt
    ),
    file.path(folder_output, sprintf("curtailment_short_track_%s.xlsx", report_month))
  )

} else {message("track_dt/curtl_dt nao disponiveis ou run_sections_monthly$short_track_curtailment = FALSE -- 4 (short-track curtailment) saltada nesta ronda.")}


##
## 5. Curtailment response, shutdown time and safe distance (delays) ----
##

if (exists("scada_dt") && isTRUE(run_sections_monthly$curtailment_response_delays)) {

  source("R/curtailment_response.R")
  source("R/curtailment_shutdown_time.R")
  source("R/curtailment_safe_distance.R")

  # turbinas_scada = "all" (monthlyReportSettings_BSH.R/_DGY.R) e' resolvido aqui contra
  # TODO o scada_dt (nao so' o mes do relatorio -- ver correcao 2026-08 em
  # resolve_turbinas_scada(), R/monthly_report_utils.R: filtrar so' pelo mes
  # excluia turbinas com SCADA instalado mas sem leituras nesse mes
  # especifico). scada_dt aqui ja nao e' filtrado por ini/end (ver "0.
  # Filter data", acima). Um vetor explicito passa tal e qual.
  turbinas_scada_resolved <- resolve_turbinas_scada(turbinas_scada, scada_dt)
  message(sprintf(
    "Turbinas SCADA usadas nesta ronda (%d): %s",
    length(turbinas_scada_resolved), paste(turbinas_scada_resolved, collapse = ", ")
  ))

  curtl_scada_dt <- curtl_dt[
    turbine %in% turbinas_scada_resolved & start >= scada_ini_monthly & start <= scada_end_monthly
  ]

  ### 5.1 Avaliacao principal (baseline apertado + resposta imediata + delta start->end)
  assess_dt <- assess_curtailment_response(
    curtl_scada_dt, scada_dt,
    start_end_gap_sec = curtailment_start_end_gap_sec, max_next_gap_sec = curtailment_max_next_gap_sec,
    drop_pct_threshold = curtailment_drop_pct_threshold, rpm_threshold = safe_shutdown_rpm
  )
  summary_assess <- summarise_curtailment_assessment(assess_dt)

  write_xlsx_local(
    list(
      Assessment   = assess_dt,
      By_status    = summary_assess$by_status,
      By_immediate = summary_assess$by_immediate,
      By_turbine   = summary_assess$by_turbine
    ),
    file.path(folder_output, sprintf("curtailment_response_assessment_%s.xlsx", report_month))
  )

  ### 5.2 Tempo ate atingir limiares de RPM (2, 1, 0), por curtailment
  tt_dt <- time_to_rpm_thresholds(
    curtl_scada_dt, scada_dt, thresholds = shutdown_time_thresholds,
    start_end_gap_sec = curtailment_start_end_gap_sec, buffer_after_end_sec = shutdown_time_buffer_sec,
    cutin_rpm = curtailment_cutin_rpm
  )
  summary_tt_by_turbine <- summarise_time_to_threshold(tt_dt)
  summary_tt_bands      <- summarise_time_to_threshold_bands(
    tt_dt, low_cut = shutdown_time_low_cut, high_cut = shutdown_time_high_cut
  )

  write_xlsx_local(
    list(
      Time_to_threshold = tt_dt,
      By_turbine        = summary_tt_by_turbine,
      Bands_40_50s      = summary_tt_bands
    ),
    file.path(folder_output, sprintf("curtailment_shutdown_time_%s.xlsx", report_month))
  )

  p_shutdown_time <- plot_time_to_threshold(tt_dt)
  if (!is.null(p_shutdown_time)) {
    ggsave(
      file.path(folder_output, sprintf("curtailment_shutdown_time_hist_%s.png", report_month)),
      plot = p_shutdown_time, width = 180, height = 200, units = "mm", dpi = 300, bg = "white"
    )
  }

  ### 5.2b Latencia de resposta e eventos sem resposta -- ver
  ### R/curtailment_response_latency.R e a nota equivalente em
  ### IDF_analysis.R secção 3.6b.
  source("R/curtailment_response_latency.R")

  latency_dt <- time_to_first_decline(
    curtl_scada_dt, scada_dt, decline_pct_threshold = curtailment_latency_decline_pct,
    start_end_gap_sec = curtailment_start_end_gap_sec, buffer_after_end_sec = shutdown_time_buffer_sec,
    cutin_rpm = curtailment_cutin_rpm
  )
  summary_latency            <- summarise_latency(latency_dt)
  summary_latency_by_turbine <- summarise_latency_by_turbine(latency_dt)
  summary_latency_bands      <- summarise_latency_bands(latency_dt)

  write_xlsx_local(
    list(
      Latency    = latency_dt,
      Overall    = summary_latency,
      By_turbine = summary_latency_by_turbine,
      Bands      = summary_latency_bands
    ),
    file.path(folder_output, sprintf("curtailment_response_latency_%s.xlsx", report_month))
  )

  p_latency <- plot_latency_histogram(latency_dt)
  ggsave(
    file.path(folder_output, sprintf("curtailment_response_latency_hist_%s.png", report_month)),
    plot = p_latency, width = 180, height = 120, units = "mm", dpi = 300, bg = "white"
  )

  # Padrao temporal da latencia (media +/- SD) -- secção "Latency Temporal
  # Pattern" do relatorio. Ver a mesma secção em IDF_analysis.R (3.6b).
  source("R/curtailment_response_timeline.R")

  latency_timeline_dt <- summarise_latency_timeline(latency_dt, unit = response_timeline_unit)
  p_latency_timeline  <- plot_latency_timeline(latency_timeline_dt)

  write_xlsx_local(
    list(Latency_timeline = latency_timeline_dt),
    file.path(folder_output, sprintf("curtailment_response_latency_timeline_%s.xlsx", report_month))
  )

  ggsave(
    file.path(folder_output, sprintf("curtailment_response_latency_timeline_%s.png", report_month)),
    plot = p_latency_timeline, width = 180, height = 100, units = "mm", dpi = 300, bg = "white"
  )

  ### 5.2c Exemplos ilustrativos de perfil de RPM -- mesma logica de
  ### IDF_analysis.R secção 8 (no_response/slowest a partir de latency_dt),
  ### aqui dentro da mesma secção 5 em vez de depender de uma secção de
  ### fenologia separada (o relatorio mensal nao tem essa secção).
  source("R/curtailment_forensic_trace.R")

  no_response_examples_dt      <- select_latency_examples(latency_dt, "no_response", n = curtailment_example_n)
  slowest_response_examples_dt <- select_latency_examples(latency_dt, "slowest", n = curtailment_example_n)

  p_no_response_examples <- plot_curtailment_events_rpm(
    no_response_examples_dt, scada_dt,
    window_before_min = curtailment_example_window_before_min,
    window_after_min = curtailment_example_window_after_min,
    title = "No-Response Events -- RPM Profile (Examples)"
  )
  if (!is.null(p_no_response_examples)) {
    ggsave(
      file.path(folder_output, sprintf("curtailment_examples_no_response_rpm_%s.png", report_month)),
      plot = p_no_response_examples, width = 16, height = 15, units = "cm", dpi = 300, bg = "white"
    )
  }

  p_slowest_response_examples <- plot_curtailment_events_rpm(
    slowest_response_examples_dt, scada_dt,
    window_before_min = curtailment_example_window_before_min,
    window_after_min = curtailment_example_window_after_min,
    title = "Slowest Responses -- RPM Profile (Examples)"
  )
  if (!is.null(p_slowest_response_examples)) {
    ggsave(
      file.path(folder_output, sprintf("curtailment_examples_slowest_response_rpm_%s.png", report_month)),
      plot = p_slowest_response_examples, width = 16, height = 15, units = "cm", dpi = 300, bg = "white"
    )
  }

  write_xlsx_local(
    list(No_response_examples = no_response_examples_dt, Slowest_response_examples = slowest_response_examples_dt),
    file.path(folder_output, sprintf("curtailment_response_examples_%s.xlsx", report_month))
  )

  ### 5.3 Safe distance (metodologia KNE)
  safe_dist_dt <- compute_safe_distance(
    curtl_scada_dt, scada_dt, track_dt,
    rotor_radius_m = safe_dist_rotor_radius_m,
    start_end_gap_sec = curtailment_start_end_gap_sec,
    rpm_threshold = safe_dist_rpm_threshold,
    speed_trim_q = safe_dist_speed_trim_q,
    already_slowing_rpm_threshold = safe_dist_already_slowing_rpm
  )
  summary_safe_dist <- summarise_safe_distance(safe_dist_dt, prioritysp)

  write_xlsx_local(
    list(
      Safe_distance = safe_dist_dt,
      Overall       = summary_safe_dist$overall,
      By_species    = summary_safe_dist$by_species
    ),
    file.path(folder_output, sprintf("curtailment_safe_distance_%s.xlsx", report_month))
  )

  p_safe_dist_hist <- plot_safe_distance_hist(
    safe_dist_dt, species_sel = prioritysp, ref_line_m = safe_dist_reference_line_m, facet = TRUE
  )

  ## altura dinamica -- plot_safe_distance_hist() usa facet_wrap(~species,
  ## ncol=3), por isso o numero de linhas da grelha varia com quantas
  ## especies (de prioritysp) tem registos este mes (de poucas ate' 13) --
  ## uma altura fixa ou fica cortada com muitas especies ou desperdica espaco
  ## com poucas. ~3.5cm por linha (pedido do Paulo) + 2.5cm fixos para
  ## titulo/eixo-x, minimo 10cm (1 linha).
  safe_dist_n_species <- data.table::uniqueN(
    safe_dist_dt[!is.na(min_safe_dist_m) & species %in% prioritysp]$species
  )
  safe_dist_plot_height_cm <- max(10, ceiling(safe_dist_n_species / 3) * 3.5 + 2.5)

  if (!is.null(p_safe_dist_hist)) {
    ggsave(
      file.path(folder_output, sprintf("curtailment_safe_distance_hist_%s.png", report_month)),
      plot = p_safe_dist_hist, width = 16, height = safe_dist_plot_height_cm, units = "cm", dpi = 300, bg = "white"
    )
  } else {
    message(sprintf("Sem safe-distance calculavel para especies prioritarias em %s -- plot 8.3 nao gerado.", report_month))
  }

} else {message("scada_dt nao disponivel ou run_sections_monthly$curtailment_response_delays = FALSE -- 5 (response/shutdown/safe distance) saltada nesta ronda.")}


##
## 6. Bi-directional ID transitions (P<->NP), global (todas as especies) ----
##
## So' o risco global de transicao P<->NP (direcao, atraso, numeros gerais) --
## NAO inclui matriz de confusao por especie (essa e' a secção 6b, abaixo,
## desligada por omissao). O metodo e' o mesmo usado na analise de remocao
## do Kestrel (R/curtailment_removal_risk.R), aqui aplicado ao conjunto
## completo de especies nao-prioritarias, nao a uma unica especie.
##

if (exists("track_dt") && exists("curtl_dt") && isTRUE(run_sections_monthly$id_transitions)) {

  source("R/id_transitions.R")

  ## reutiliza monthly_richness_dt calculado na secção 2 (mesmo track_dt);
  ## recalcula aqui de forma defensiva, caso a secção 2 tenha sido saltada
  if (!exists("monthly_richness_dt")) monthly_richness_dt <- track_species_summary(track_dt)

  monthly_id_risk_dt <- classify_id_transition_risk(
    monthly_richness_dt, track_dt, curtl_dt, prioritysp,
    late_time_threshold_sec = id_transition_late_time_sec,
    late_dist_threshold_m = track_proximity_threshold_m
  )
  monthly_id_risk_summary <- summarise_id_transition_risk(monthly_id_risk_dt, curtl_dt)
  monthly_id_late_cases_dt <- id_transition_late_cases(monthly_id_risk_dt, curtl_dt)

  write_xlsx_local(
    list(
      ID_transition_risk    = monthly_id_risk_dt,
      Risk_by_direction     = monthly_id_risk_summary$by_direction,
      Risk_PNP_curtailments = monthly_id_risk_summary$pnp_curtailments,
      Late_criteria_compare = monthly_id_risk_summary$late_criteria_compare,
      Late_cases_detail     = monthly_id_late_cases_dt
    ),
    file.path(folder_output, sprintf("id_transitions_%s.xlsx", report_month))
  )

  p_monthly_late_time <- plot_late_time_distribution(monthly_id_risk_dt, threshold_sec = id_transition_late_time_sec)
  ggsave(
    file.path(folder_output, sprintf("id_transition_late_time_dist_%s.png", report_month)),
    plot = p_monthly_late_time, width = 7, height = 4, dpi = 300, bg = "white"
  )

  p_monthly_late_dist <- plot_late_dist_distribution(monthly_id_risk_dt, threshold_m = track_proximity_threshold_m)
  ggsave(
    file.path(folder_output, sprintf("id_transition_late_dist_dist_%s.png", report_month)),
    plot = p_monthly_late_dist, width = 7, height = 4, dpi = 300, bg = "white"
  )

} else {message("track_dt/curtl_dt nao disponiveis ou run_sections_monthly$id_transitions = FALSE -- 6 (ID transitions) saltada nesta ronda.")}


##
## 6b. Species confusion matrix (opcional, DESLIGADA por omissao) ----
##
## Que outras especies aparecem no mesmo track que qualquer uma das especies
## em id_confusion_species_of_interest (ver inputs/monthlyReportSettings_BSH.R/_DGY.R --
## aceita 1 ou varias) -- analise pontual (ex: Egyptian-Vulture/Steppe-Eagle
## por omissao, as especies dos incidentes de fatalidade conhecidos), nao uma
## metrica mensal de rotina. Ligar via run_sections_monthly$id_confusion =
## TRUE e ajustar id_confusion_species_of_interest quando for preciso.
##

## Limpar estado de uma corrida anterior NA MESMA sessao R -- source() nao
## remove variaveis nao tocadas pela corrida atual. Sem isto, se esta
## secção tivesse corrido com run_sections_monthly$id_confusion = TRUE numa
## corrida anterior (mesma sessao) e agora estiver FALSE,
## monthly_id_confusion_summary continuaria a "existir" (desatualizado, de
## outra corrida/mes) -- o relatorio mostraria dados errados na secção 9.2
## em vez de a saltar, e id_confusion_species_label (so' criada dentro do
## bloco abaixo) ficaria em falta, causando "object not found".
rm(list = intersect(c("monthly_id_confusion_summary", "id_confusion_species_label"), ls()))

if (exists("track_dt") && exists("curtl_dt") && isTRUE(run_sections_monthly$id_confusion)) {

  source("R/id_transitions.R")

  if (!exists("monthly_richness_dt")) monthly_richness_dt <- track_species_summary(track_dt)

  monthly_id_confusion_summary <- summarise_species_confusion(
    track_dt, monthly_richness_dt, curtl_dt, id_confusion_species_of_interest
  )

  # id_confusion_species_of_interest pode ter varias especies -- juntar num
  # unico texto/nome de ficheiro (sprintf com um vetor de tamanho >1
  # devolveria varios ficheiros/titulos, nao 1)
  id_confusion_species_label <- paste(id_confusion_species_of_interest, collapse = " & ")

  write_xlsx_local(
    list(
      Confusion_rate_compare = monthly_id_confusion_summary$rate_compare,
      Confusion_general      = monthly_id_confusion_summary$confusion_general,
      Confusion_curtailments = monthly_id_confusion_summary$confusion_curtailments
    ),
    file.path(folder_output, sprintf(
      "id_confusion_%s_%s.xlsx", paste(id_confusion_species_of_interest, collapse = "_"), report_month
    ))
  )

} else {message("run_sections_monthly$id_confusion = FALSE (por omissao) -- 6b (species confusion matrix) saltada nesta ronda.")}


##
## 7. Biological flight metrics (velocidade/altura de voo por especie) ----
##

if (exists("track_dt") && isTRUE(run_sections_monthly$bio_flight_metrics)) {

  source("R/bio_flight_metrics.R")

  monthly_flight_base_dt <- flight_metrics_base(
    track_dt, prioritysp, min_track_points = flight_min_track_points,
    speed_ms_min = flight_speed_ms_min, speed_ms_max = flight_speed_ms_max
  )
  monthly_flight_speed_summary_dt  <- summarise_flight_speed(monthly_flight_base_dt)
  monthly_flight_height_summary_dt <- summarise_flight_height(
    monthly_flight_base_dt, risk_height_lower = riskHeight_lower, risk_height_upper = riskHeight_upper
  )

  write_xlsx_local(
    list(
      Flight_speed_by_species  = monthly_flight_speed_summary_dt,
      Flight_height_by_species = monthly_flight_height_summary_dt
    ),
    file.path(folder_output, sprintf("bio_flight_metrics_%s.xlsx", report_month))
  )

  p_monthly_flight_metrics <- plot_flight_metrics_distribution(monthly_flight_base_dt, riskHeight_lower, riskHeight_upper)
  ggsave(
    file.path(folder_output, sprintf("bio_flight_metrics_distribution_%s.png", report_month)),
    plot = p_monthly_flight_metrics, width = 16, height = 15, units = "cm", dpi = 300, bg = "white"
  )

} else {message("track_dt nao disponivel ou run_sections_monthly$bio_flight_metrics = FALSE -- 7 (bio flight metrics) saltada nesta ronda.")}


##
## 8. Minimum individuals per time bin ----
##

if (exists("track_dt") && isTRUE(run_sections_monthly$min_individuals)) {

  source("R/track_min_individuals.R")

  monthly_min_indiv_bins_dt <- count_min_individuals_per_bin(
    track_dt, species = prioritysp,
    bin_min = min_individuals_bin_min, merge_dist_m = min_individuals_merge_dist_m
  )
  monthly_min_indiv_summary_dt <- summarise_min_individuals(monthly_min_indiv_bins_dt)
  monthly_min_indiv_daily_dt   <- summarise_daily_max_individuals(monthly_min_indiv_bins_dt)

  write_xlsx_local(
    list(
      Min_individuals_bins    = monthly_min_indiv_bins_dt,
      Min_individuals_summary = monthly_min_indiv_summary_dt,
      Min_individuals_daily   = monthly_min_indiv_daily_dt
    ),
    file.path(folder_output, sprintf("min_individuals_per_bin_%s.xlsx", report_month))
  )

  # species_sel = prioritysp (nao o default da funcao, so' 2 especies) --
  # mostrar todas as especies prioritarias, 1 painel por especie -- exceto
  # "Protected" (categoria generica, nao 1 especie concreta), removida deste
  # plot a pedido do Paulo (2026-08)
  p_monthly_min_indiv_daily <- plot_daily_max_individuals(
    monthly_min_indiv_daily_dt, species_sel = setdiff(prioritysp, "Protected"),
    date_breaks = "1 week", date_labels = "%d %b"
  )
  ggsave(
    file.path(folder_output, sprintf("min_individuals_daily_max_%s.png", report_month)),
    plot = p_monthly_min_indiv_daily, width = 16, height = 22, units = "cm", dpi = 300, bg = "white"
  )

} else {message("track_dt nao disponivel ou run_sections_monthly$min_individuals = FALSE -- 8 (min individuals) saltada nesta ronda.")}


## 9. Technical Summary (secção sem numeração, topo do relatorio -- ver
## report/monthly_report_template.rmd) ----
##
## Pedido do Paulo (2026-09): 6 frases de contexto antes do relatorio
## detalhado, cada uma cruzando um objeto JA calculado numa secção acima --
## nenhum calculo novo sobre os dados brutos aqui, so' agregados farm-wide
## (ver R/monthly_technical_summary.R). Cada bloco fica com valores NA/0
## (guardado por exists()) se a secção de origem estiver desligada
## (run_sections_monthly) ou sem dados este mes -- o Rmd omite a frase
## correspondente nesse caso.

source("R/monthly_technical_summary.R")

if (exists("idf_availability_summary")) {
  techsum_availability <- summarise_availability_overall(idf_availability_summary$by_idf)
} else {
  techsum_availability <- NULL
}

## Disponibilidade "para efeitos de contrato" -- raw vs. net/confirmado vs.
## sem evidencia (pendente revisao manual), farm-wide -- summarise_net_availability(),
## R/offline_curtailment_check.R (ja sourced na secção "1. System
## availability" acima). offline_evidence_summary tambem vem dessa secção.
if (!is.null(techsum_availability) && exists("offline_evidence_summary")) {
  net_availability_overall <- summarise_net_availability(techsum_availability, offline_evidence_summary$overall)
} else {
  net_availability_overall <- NULL
}

if (exists("monthly_species_curt_by_group_dt")) {
  techsum_curtl_split <- summarise_curtailment_priority_split(monthly_species_curt_by_group_dt)
} else {
  techsum_curtl_split <- NULL
}

# summary_latency (secção 5) ja e' 1 linha farm-wide com mean_latency_sec/
# n_no_response/pct_no_response -- sem agregacao propria a fazer aqui
techsum_latency <- if (exists("summary_latency")) summary_latency else NULL

if (exists("tt_dt")) {
  techsum_shutdown <- summarise_shutdown_overall(tt_dt, stopped_threshold = safe_shutdown_rpm)
} else {
  techsum_shutdown <- NULL
}

if (exists("monthly_id_risk_summary")) {
  techsum_unnecessary <- summarise_unnecessary_curtailments(monthly_id_risk_summary$pnp_curtailments)
} else {
  techsum_unnecessary <- NULL
}


##
## Export monthly report (Word, via Rmd) ----
##

source("R/report.R")

source("R/methodology_notes.R")
monthly_report_params <- list(
  data_sources  = build_data_sources_table(track_dt_unfilt, curtl_dt_unfilt, scada_dt_unfilt, heartb_dt_unfilt),
  timezone_name = proj_timezone,
  title         = report_title_monthly,
  project_ref   = project_ref,
  report_month  = report_month,
  report_start  = as.character(report_start),
  report_end    = as.character(report_end),
  analysis_date = format(Sys.time(), "%Y-%m-%d"),
  username      = username,
  code_version  = code_version,

  # Technical Summary (secção sem numeração, topo do relatorio) -- valores
  # escalares extraidos dos objetos techsum_* calculados na secção 9 acima
  # (cada um NULL se a secção de origem estivesse desligada/sem dados este
  # mes -- o Rmd omite so' a frase correspondente, nao o resto da secção)
  techsum_daylight_mins_total = if (!is.null(techsum_availability)) techsum_availability$daylight_mins_total else NULL,
  techsum_offline_mins_total  = if (!is.null(techsum_availability)) techsum_availability$offline_mins_total else NULL,
  techsum_offline_pct         = if (!is.null(techsum_availability)) techsum_availability$offline_pct else NULL,
  net_availability_overall    = net_availability_overall,

  techsum_curtl_priority_n      = if (!is.null(techsum_curtl_split)) techsum_curtl_split$priority_n else NULL,
  techsum_curtl_priority_pct    = if (!is.null(techsum_curtl_split)) techsum_curtl_split$priority_pct else NULL,
  techsum_curtl_nonpriority_n   = if (!is.null(techsum_curtl_split)) techsum_curtl_split$nonpriority_n else NULL,
  techsum_curtl_nonpriority_pct = if (!is.null(techsum_curtl_split)) techsum_curtl_split$nonpriority_pct else NULL,

  techsum_latency_mean_sec = if (!is.null(techsum_latency)) techsum_latency$mean_latency_sec else NULL,
  techsum_no_response_n    = if (!is.null(techsum_latency)) techsum_latency$n_no_response else NULL,
  techsum_no_response_pct  = if (!is.null(techsum_latency)) techsum_latency$pct_no_response else NULL,

  techsum_shutdown_mean_sec = if (!is.null(techsum_shutdown)) techsum_shutdown$mean_time_sec else NULL,
  techsum_shutdown_max_sec  = if (!is.null(techsum_shutdown)) techsum_shutdown$max_time_sec else NULL,

  techsum_unnecessary_n   = if (!is.null(techsum_unnecessary)) techsum_unnecessary$n else NULL,
  techsum_unnecessary_pct = if (!is.null(techsum_unnecessary)) techsum_unnecessary$pct_of_total else NULL,

  data_summary = if (exists("monthly_data_summary_dt")) monthly_data_summary_dt else NULL,
  coverage_summary = if (exists("monthly_coverage_summary_dt")) monthly_coverage_summary_dt else NULL,
  coverage_plot    = if (exists("p_monthly_coverage")) p_monthly_coverage else NULL,
  scada_coverage_category_summary = if (exists("scada_coverage_category_summary_dt")) scada_coverage_category_summary_dt else NULL,
  coverage_considered_turbines_text = if (exists("coverage_considered_turbines_text")) coverage_considered_turbines_text else NULL,
  coverage_incomplete_turbines_text = if (exists("coverage_incomplete_turbines_text")) coverage_incomplete_turbines_text else NULL,

  availability_by_idf   = if (exists("idf_availability_summary")) idf_availability_summary$by_idf else NULL,
  availability_plot_cal = if (exists("p_availability_cal")) p_availability_cal else NULL,
  availability_plot_freq = if (exists("p_availability_freq")) p_availability_freq else NULL,
  availability_plot_spatial = if (exists("p_availability_spatial")) p_availability_spatial else NULL,
  availability_plot_spatial_net = if (exists("p_availability_spatial_net")) p_availability_spatial_net else NULL,

  offline_evidence_by_idf   = if (exists("offline_evidence_summary")) offline_evidence_summary$by_idf else NULL,
  offline_evidence_overall  = if (exists("offline_evidence_summary")) offline_evidence_summary$overall else NULL,
  offline_evidence_scope_note = if (exists("offline_evidence_turbines_res") && isTRUE(offline_evidence_turbines_res$used_geometric_fallback)) OFFLINE_EVIDENCE_SCOPE_NOTE else NULL,

  richness_dt         = if (exists("monthly_richness_summary")) monthly_richness_summary$by_n_species else NULL,
  entropy_plot        = if (exists("p_monthly_entropy")) p_monthly_entropy else NULL,
  # richness_plot (histograma de n_species por track) removida do docx por
  # pedido -- p_monthly_richness continua a ser calculado e gravado em
  # outputs/ (ver secção 2, acima), so' deixou de ser passado ao Rmd

  curtl_by_species_dt = if (exists("monthly_species_curt_by_species_dt")) monthly_species_curt_by_species_dt else NULL,
  curtl_by_group_dt   = if (exists("monthly_species_curt_by_group_dt")) monthly_species_curt_by_group_dt else NULL,

  short_track_summary_dt = if (exists("monthly_short_track_summary_dt")) monthly_short_track_summary_dt else NULL,

  latency_by_turbine      = if (exists("summary_latency_by_turbine")) summary_latency_by_turbine else NULL,
  latency_bands           = if (exists("summary_latency_bands")) summary_latency_bands else NULL,
  latency_plot            = if (exists("p_latency")) p_latency else NULL,
  latency_timeline_plot   = if (exists("p_latency_timeline")) p_latency_timeline else NULL,
  latency_n_no_data       = if (exists("summary_latency")) summary_latency$n_no_data else NULL,
  latency_pct_no_data     = if (exists("summary_latency")) summary_latency$pct_no_data else NULL,
  latency_n_below_cutin   = if (exists("summary_latency")) summary_latency$n_below_cutin else NULL,
  latency_pct_below_cutin = if (exists("summary_latency")) summary_latency$pct_below_cutin else NULL,

  no_response_examples_plot      = if (exists("p_no_response_examples")) p_no_response_examples else NULL,
  slowest_response_examples_plot = if (exists("p_slowest_response_examples")) p_slowest_response_examples else NULL,
  n_no_response_examples         = if (exists("no_response_examples_dt")) nrow(no_response_examples_dt) else NULL,
  n_slowest_examples             = if (exists("slowest_response_examples_dt")) nrow(slowest_response_examples_dt) else NULL,
  xlsx_curtailment_examples      = if (exists("report_month")) sprintf("curtailment_response_examples_%s.xlsx", report_month) else NULL,

  shutdown_by_turbine = if (exists("summary_tt_by_turbine")) summary_tt_by_turbine else NULL,
  shutdown_bands      = if (exists("summary_tt_bands")) summary_tt_bands else NULL,
  shutdown_plot       = if (exists("p_shutdown_time")) p_shutdown_time else NULL,

  safe_dist_overall     = if (exists("summary_safe_dist")) summary_safe_dist$overall else NULL,
  safe_dist_by_species  = if (exists("summary_safe_dist")) summary_safe_dist$by_species else NULL,
  safe_dist_plot        = if (exists("p_safe_dist_hist")) p_safe_dist_hist else NULL,
  # fallback (3.94in = 10cm, o valor fixo antigo) so' usado se a secção 5 nao
  # correr -- nesse caso safe_dist_plot tambem e' NULL e nada e' desenhado,
  # mas o chunk do Rmd ainda precisa de um fig.height numerico valido
  safe_dist_plot_height_in = if (exists("safe_dist_plot_height_cm")) safe_dist_plot_height_cm / 2.54 else 3.94,

  id_risk_by_direction = if (exists("monthly_id_risk_summary")) monthly_id_risk_summary$by_direction else NULL,
  id_confusion_species = if (exists("monthly_id_confusion_summary")) id_confusion_species_label else NULL,
  id_confusion_general = if (exists("monthly_id_confusion_summary")) monthly_id_confusion_summary$confusion_general else NULL,

  flight_speed_by_species  = if (exists("monthly_flight_speed_summary_dt")) monthly_flight_speed_summary_dt else NULL,
  flight_height_by_species = if (exists("monthly_flight_height_summary_dt")) monthly_flight_height_summary_dt else NULL,
  flight_metrics_plot      = if (exists("p_monthly_flight_metrics")) p_monthly_flight_metrics else NULL,

  min_indiv_summary = if (exists("monthly_min_indiv_summary_dt")) monthly_min_indiv_summary_dt else NULL,
  min_indiv_daily_plot = if (exists("p_monthly_min_indiv_daily")) p_monthly_min_indiv_daily else NULL,

  ## Literais de configuracao (monthlyReportSettings_BSH.R/_DGY.R) -- so' para texto
  ## descritivo no Rmd (ver report/monthly_report_template.rmd), NAO
  ## controlam nenhum calculo aqui. Sempre definidos independentemente dos
  ## switches de run_sections_monthly (sao literais de settings, nao
  ## objetos calculados).
  heartbeat_interval_min    = heartbeat_interval_min,
  heartbeat_offline_gap_min = heartbeat_offline_gap_min,
  idf_availability_top_n    = idf_availability_top_n,
  availability_cal_body_top_n = if (exists("availability_cal_body_top_n")) availability_cal_body_top_n else NULL,
  availability_cal_extended_filename = if (exists("availability_cal_extended_filename")) availability_cal_extended_filename else NULL,

  # Nomes (basename) dos xlsx de anexo -- 1 por tabela do corpo do
  # relatorio com o mesmo dado (ou mais completo) num workbook, para a
  # frase "ver anexo ...xlsx" logo apos essa tabela -- pedido do Paulo,
  # 2026-09 (mesma convencao do relatorio anual, report/report_template.rmd).
  # Todos com sprintf(..., report_month) -- mesmo padrao de nomes ja usado
  # em cada write_xlsx_local() correspondente, acima.
  xlsx_data_summary        = sprintf("data_summary_%s.xlsx", report_month),
  xlsx_data_coverage       = sprintf("data_coverage_%s.xlsx", report_month),
  xlsx_offline_evidence    = sprintf("offline_evidence_detail_%s.xlsx", report_month),
  xlsx_availability        = sprintf("idf_availability_%s.xlsx", report_month),
  xlsx_availability_spatial = sprintf("idf_availability_spatial_%s.xlsx", report_month),
  xlsx_observed_species    = sprintf("observed_species_%s.xlsx", report_month),
  xlsx_curtailment_species = sprintf("curtailment_species_%s.xlsx", report_month),
  xlsx_short_track         = sprintf("curtailment_short_track_%s.xlsx", report_month),
  xlsx_shutdown_time       = sprintf("curtailment_shutdown_time_%s.xlsx", report_month),
  xlsx_latency             = sprintf("curtailment_response_latency_%s.xlsx", report_month),
  xlsx_safe_dist           = sprintf("curtailment_safe_distance_%s.xlsx", report_month),
  xlsx_id_transitions      = sprintf("id_transitions_%s.xlsx", report_month),
  xlsx_flight_metrics      = sprintf("bio_flight_metrics_%s.xlsx", report_month),
  xlsx_min_indiv           = sprintf("min_individuals_per_bin_%s.xlsx", report_month),

  shorttrack_min_points   = shorttrack_min_points,
  shorttrack_eval_range_m = shorttrack_eval_range,

  curtailment_start_end_gap_sec  = curtailment_start_end_gap_sec,
  curtailment_max_next_gap_sec   = curtailment_max_next_gap_sec,
  curtailment_drop_pct_threshold = curtailment_drop_pct_threshold,
  safe_shutdown_rpm               = safe_shutdown_rpm,
  turbinas_scada_used = if (exists("turbinas_scada_resolved")) paste(turbinas_scada_resolved, collapse = ", ") else NULL,

  shutdown_time_thresholds = shutdown_time_thresholds,
  shutdown_time_low_cut  = shutdown_time_low_cut,
  shutdown_time_high_cut = shutdown_time_high_cut,
  shutdown_time_buffer_sec = shutdown_time_buffer_sec,

  curtailment_latency_decline_pct = curtailment_latency_decline_pct,
  curtailment_cutin_rpm           = curtailment_cutin_rpm,
  response_timeline_unit          = response_timeline_unit,

  curtailment_example_window_before_min = curtailment_example_window_before_min,
  curtailment_example_window_after_min  = curtailment_example_window_after_min,

  safe_dist_reference_line_m    = safe_dist_reference_line_m,
  safe_dist_rotor_radius_m      = safe_dist_rotor_radius_m,
  safe_dist_rpm_threshold        = safe_dist_rpm_threshold,
  safe_dist_already_slowing_rpm  = safe_dist_already_slowing_rpm,

  id_transition_late_time_sec = id_transition_late_time_sec,
  track_proximity_threshold_m = track_proximity_threshold_m,

  flight_min_track_points = flight_min_track_points,
  flight_speed_ms_min     = flight_speed_ms_min,
  flight_speed_ms_max     = flight_speed_ms_max,
  riskHeight_lower         = riskHeight_lower,
  riskHeight_upper         = riskHeight_upper,

  min_individuals_bin_min       = min_individuals_bin_min,
  min_individuals_merge_dist_m  = min_individuals_merge_dist_m
)

## Reutiliza o template Word da empresa (estilos, cabecalho/rodape com
## numeracao de pagina) -- ver comentario em R/report.R (build_idf_report).
if (isTRUE(generate_report)) {
  build_idf_report(
    output_file    = file.path(folder_output, sprintf("%s_WPP_IDF_monthly_report_%s.docx", farm_code, report_month)),
    report_params  = monthly_report_params,
    template       = "report/monthly_report_template.rmd",
    reference_docx = file.path(folder_input, "Mod.001.05_template_documentos_gerais.docx")
  )
} else {
  message("generate_report = FALSE -- .docx NAO gerado nesta ronda (tabelas/objetos continuam disponiveis no ambiente e nos xlsx de anexo).")
}


##
## Zip do output mensal ----
##
## Pedido do Paulo, 2026-09: 1 unico ficheiro .zip por parque/mes, ao LADO
## da propria pasta do mes (outputs/monthly/<farm_code>/), nao dentro dela
## -- zippar folder_output para dentro de si mesma entraria num ciclo
## infinito. Nome "<farm_code>_WWE_IDF_MonthlyReport_<report_month>.zip".
## Fica-se com os 2: a pasta "<report_month>/" tal como sempre (docx, xlsx,
## png soltos, para abrir/editar diretamente) e o .zip ao lado (para
## enviar/arquivar como 1 unico ficheiro).
##
## zip::zip() (pacote, instalado automaticamente se preciso -- ver
## "packages" no topo deste ficheiro) em vez de utils::zip(): este ultimo
## depende de um executavel "zip" externo no PATH do sistema, normalmente
## AUSENTE numa instalacao Windows tipica (falha silenciosamente ou com
## "zip: command not found" conforme a shell) -- zip::zip() e' pure R/C,
## sem essa dependencia.
##
## setwd() temporario (repor sempre no fim, mesmo em erro -- tryCatch(...,
## finally=), NAO on.exit(): este script corre ao nivel de topo (source()),
## nao dentro de uma funcao -- on.exit() so' tem efeito dentro de uma frame
## de funcao, ficaria sem efeito nenhum aqui, e o working directory nunca
## seria reposto se zip::zip() falhasse a meio) para a pasta ACIMA de
## folder_output: zip::zip() grava os caminhos dos ficheiros tal como
## dados; sem isto, o caminho completo ("outputs/monthly/BSH/2026-08/...")
## ficava gravado dentro do zip, em vez de so' "2026-08/..." (a pasta do
## mes como topo do arquivo, o que se espera ao descomprimir).

zip_name <- sprintf("%s_WWE_IDF_MonthlyReport_%s.zip", farm_code, report_month)
zip_path <- normalizePath(file.path(dirname(folder_output), zip_name), mustWork = FALSE)

if (dir.exists(folder_output) && length(list.files(folder_output, recursive = TRUE)) > 0) {

  # apaga um .zip de uma corrida anterior no mesmo mes antes de gravar --
  # garante um arquivo limpo (sem ficheiros entretanto apagados/renomeados
  # a ficarem "presos" dentro do zip), em vez de confiar no comportamento
  # de sobrescrita por omissao de zip::zip()
  if (file.exists(zip_path)) file.remove(zip_path)

  old_wd <- getwd()
  tryCatch({
    setwd(dirname(folder_output))
    # exclui ficheiros de lock temporarios do Office ("~$nome.xlsx") --
    # criados pelo Windows/Excel enquanto um xlsx da pasta do mes fica
    # aberto; zip::zip() falha a abrir esse ficheiro bloqueado pelo SO em
    # vez de o ignorar (visto no DGY, 2026-09, com um xlsx aberto no
    # Excel). Listar os ficheiros explicitamente (em vez de passar so' o
    # nome da pasta) permite filtrar antes de chamar zip::zip().
    zip_files <- list.files(basename(folder_output), recursive = TRUE, all.files = TRUE)
    zip_files <- zip_files[!grepl("^~\\$", basename(zip_files))]
    zip::zip(zipfile = zip_path, files = file.path(basename(folder_output), zip_files))
    message(sprintf("Zip do relatorio mensal gravado: '%s'.", zip_path))
  }, finally = setwd(old_wd))

} else {
  message(sprintf("Zip do relatorio mensal saltado -- '%s' nao existe ou esta vazia.", folder_output))
}
