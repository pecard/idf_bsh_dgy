##
## Read Curtailments data (ordens de paragem/curtailment)
##
## Depende de: readxl, janitor, lubridate, data.table, R/read_utils.R (nao precisa de dplyr/tidyverse anexados)
##
## read_xlsx() abaixo e' sempre com o prefixo readxl:: -- outro pacote
## carregado no mesmo script (ex: openxlsx) pode tambem exportar uma funcao
## com este nome mas assinatura diferente; sem o prefixo, o ultimo pacote
## anexado (library()) na ordem de "packages" ganha o nome no search path,
## e a chamada falha com algo como "unused arguments (sheet = 1, skip = 1)"
## -- ja aconteceu (2026-08).
##

read_curtailments_data <- function(databases_dirs, pattern, tz = "UTC", farm_pattern = NULL) {

  files <- list_files_multi_dir(databases_dirs, pattern, farm_pattern)
  if (length(files) == 0L) return(NULL)

  # Auto-contido: so' usa funcoes com prefixo de pacote (readxl::, janitor::, lubridate::, data.table::) e
  # devolve data.table, como os outros leitores -- nao depende de dplyr/tidyverse estarem anexados (erro real 2026-12:
  # 'could not find function "mutate"' quando o script nao anexava o tidyverse)
  read_one_file <- function(f) {
    x <- data.table::as.data.table(janitor::clean_names(readxl::read_xlsx(f, sheet = 1, skip = 1)))
    x[, `:=`(
      start = lubridate::as_datetime(start),
      end   = lubridate::as_datetime(end),
      # forcar character explicitamente -- se uma destas colunas vier totalmente vazia num ficheiro (ex: turbina nao
      # preenchida em nenhuma linha), o readxl infere-a como logical (NA) e a combinacao com os outros ficheiros
      # falharia (character vs logical)
      turbine  = as.character(turbine),
      track_id = as.character(track_id),
      species  = as.character(species)
    )]
    x
  }

  dt <- data.table::rbindlist(lapply(files, read_one_file), use.names = TRUE, fill = TRUE)
  dt <- unique(dt)  # remover linhas duplicadas -- ex: mesmo ficheiro/periodo repetido entre diretorios diferentes
  # mesma ordem (turbina + inicio + fim + track) em mais de um ficheiro -- ver remove_duplicate_records(), R/read_utils.R
  dt <- remove_duplicate_records(dt, intersect(c("turbine", "start", "end", "track_id"), names(dt)), "Curtailments")

  # fonte (portal IdentiFlight) ja vem em hora LOCAL (confirmado), nao UTC --
  # force_tz() reinterpreta os mesmos numeros do relogio como sendo tz local,
  # SEM deslocar o instante (with_tz() deslocaria +/- o offset, dando horas
  # absolutas erradas -- foi o bug que motivou esta correcao)
  dt[, `:=`(
    start = lubridate::force_tz(start, tz),
    end   = lubridate::force_tz(end, tz)
  )]
  dt[, monthy_y := format(as.Date(start), "%Y-%m")]

  dt[]
}
