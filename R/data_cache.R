##
## Cache local (fst) para os datasets grandes (tracks, curtailments, SCADA,
## heartbeats) -- evita reler todos os ficheiros brutos via read_*_data()
## (pode demorar muito, com datasets na ordem dos milhoes de linhas, que so
## tendem a crescer ao longo do projeto) sempre que se corre o script.
##
## fst e' usado por ser o formato mais rapido para gravar/ler data.table
## "planos" (sem colunas de lista/geometria) -- e o caso dos 4 datasets.
##
## load_or_read_cache(cache_file, read_fn, force_reread = FALSE, tz = NULL):
##   se cache_file existir e force_reread = FALSE, le e devolve a cache;
##   senao corre read_fn(), grava o resultado em cache_file e devolve-o.
##
## tz: fst NAO preserva o atributo tzone das colunas POSIXct no round-trip
## (so preserva o instante em si -- POSIXct e sempre segundos desde epoch em
## UTC internamente, o tzone e so metadata de apresentacao/parsing de datas).
## Sem isto, depois de carregar da cache os timestamps voltam sem a tzone
## local (proj_timezone) que read_*_data() tinha aplicado -- reaplicar o
## atributo aqui NAO altera o instante, so corrige a "etiqueta" perdida.
## Passa tz = proj_timezone sempre que o objeto tiver colunas POSIXct.
##
## Depende de: fst, data.table
##
## Uso:
##   source("R/data_cache.R")
##   track_dt_unfilt <- load_or_read_cache(
##     file.path(folder_cache, "track_dt_unfilt.fst"),
##     function() read_tracks_data(databases_dirs, trackreport_pattern, tz = proj_timezone),
##     force_reread = force_reread_cache,
##     tz = proj_timezone
##   )
##


## TRUE se o ficheiro de cache existente tem pelo menos 1 linha (le so' a 1.a)
cache_has_rows <- function(cache_file) {
  tryCatch(nrow(fst::read_fst(cache_file, from = 1L, to = 1L)) > 0L, error = function(e) FALSE)
}

load_or_read_cache <- function(cache_file, read_fn, force_reread = FALSE, tz = NULL) {

  if (!force_reread && file.exists(cache_file)) {
    dt <- fst::read_fst(cache_file, as.data.table = TRUE)
    if (!is.null(tz)) {
      posix_cols <- names(dt)[vapply(dt, inherits, logical(1), what = "POSIXct")]
      for (col in posix_cols) {
        x <- dt[[col]]
        attr(x, "tzone") <- tz
        data.table::set(dt, j = col, value = x)
      }
    }
    cat(sprintf("Cache: '%s' carregada (%d linhas).\n", cache_file, nrow(dt)))
    data.table::setattr(dt, "cache_mtime", file.mtime(cache_file))
    return(dt)
  }

  dt <- read_fn()

  # read_fn() pode devolver NULL quando nao ha ficheiros a ler, 0 ficheiros
  # apos o filtro de pattern/farm_pattern -- pode ser um problema real (ex:
  # padrao errado) ou um gap genuino de dados (ex: um mes sem ficheiros
  # disponiveis, como o gap de SCADA de junho encontrado 2026-08). Sem esta
  # guarda, fst::write_fst(NULL, ...) falhava com um erro criptico ("Please
  # make sure 'x' is a data frame"), sem indicar a causa real.
  if (is.null(dt)) {
    message(sprintf(
      "load_or_read_cache: read_fn() nao devolveu dados para '%s' (0 ficheiros encontrados?) -- a gravar cache vazia.",
      cache_file
    ))
    dt <- data.table::data.table()
  }

  # PROTECAO: uma releitura que nao devolve linhas NAO substitui uma cache existente com dados (ex: drive de dados nao
  # montada, padrao ou filtro de parque errado, pasta vazia) -- regravar vazio apagaria silenciosamente os dados em
  # cache e a causa so' se veria nos relatorios. Pede-se a correcao do problema e a cache fica intacta. Sem cache
  # anterior (ou ja vazia), grava-se a cache vazia como antes (gap genuino de dados).
  if (nrow(dt) == 0L && file.exists(cache_file) && cache_has_rows(cache_file)) {
    stop(sprintf(paste0("load_or_read_cache: a releitura de '%s' nao devolveu nenhuma linha, mas a cache existente tem dados. ",
                        "A cache NAO foi alterada. Confirmar que a pasta de dados esta' acessivel (drive montada?) e que o padrao/filtro de parque ",
                        "encontra ficheiros; para apagar mesmo a cache, remover o ficheiro '%s' primeiro."),
                 cache_file, cache_file), call. = FALSE)
  }

  dir.create(dirname(cache_file), showWarnings = FALSE, recursive = TRUE)
  fst::write_fst(dt, cache_file)
  cat(sprintf("Cache: '%s' gravada (%d linhas).\n", cache_file, nrow(dt)))
  dt <- data.table::as.data.table(dt)
  data.table::setattr(dt, "cache_mtime", file.mtime(cache_file))

  dt
}


## Evita reler a cache do disco (fst::read_fst(), varios milhoes de linhas
## nos datasets maiores) quando o objeto ja esta em memoria de uma corrida
## anterior NA MESMA sessao R -- ex: gerar o relatorio mensal para varios
## meses seguidos sem reiniciar o R, ou correr IDF_analysis.R e depois
## IDF_monthly_report.R na mesma sessao (os 2 usam os MESMOS ficheiros de
## cache/objetos "_unfilt", que nao dependem do mes do relatorio -- so' a
## filtragem por mes, feita depois, e' que muda). Chamar com
## `current = if (exists("nome_do_objeto")) nome_do_objeto else NULL`.
##
## force_reread = TRUE ignora sempre o que estiver em memoria e vai ao
## disco (ou aos ficheiros brutos, conforme load_or_read_cache()) -- e'
## o caso de "acabei de descarregar dados novos", onde o objeto em
## memoria pode estar desatualizado.
##
## Uso:
##   track_dt_unfilt <- reuse_or_load_cache(
##     if (exists("track_dt_unfilt")) track_dt_unfilt else NULL,
##     "track_dt_unfilt", file.path(folder_cache, "track_dt_unfilt.fst"),
##     function() read_tracks_data(databases_dirs, trackreport_pattern, tz = proj_timezone),
##     force_reread = force_reread_cache_monthly, tz = proj_timezone
##   )

reuse_or_load_cache <- function(current, name, cache_file, read_fn, force_reread = FALSE, tz = NULL) {

  if (!force_reread && !is.null(current)) {
    ## O objeto em memoria so' e' reutilizado se a cache em disco NAO for mais recente do que a que lhe deu origem (data de
    ## modificacao registada em "cache_mtime" quando foi carregado/gravado); senao fica desatualizado, ex: a cache foi
    ## regravada por outra corrida (releitura de ficheiros novos) depois de o objeto ter sido carregado nesta sessao.
    mt <- attr(current, "cache_mtime")
    stale <- file.exists(cache_file) && (is.null(mt) || isTRUE(file.mtime(cache_file) > mt))
    if (!stale) {
      cat(sprintf("Cache: '%s' ja em memoria (%d linhas) -- reutilizada sem tocar no disco.\n", name, nrow(current)))
      return(current)
    }
    cat(sprintf("Cache: '%s' em memoria esta' desatualizada (a cache em disco e' mais recente ou nao tem data registada) -- a recarregar do disco.\n", name))
  }

  load_or_read_cache(cache_file, read_fn, force_reread = force_reread, tz = tz)
}
