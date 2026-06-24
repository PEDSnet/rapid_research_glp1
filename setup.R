## Load argos & any other packages that you need
library(argos)
library(srcr)
library(dplyr)
library(RPostgres)

## VERSIONING IMPORTANT -- make sure they align
library(dbplyr)  
packageVersion('dbplyr')
library(DBI)
packageVersion('DBI')
library(RPresto) 
packageVersion('RPresto')

## Recent updates to srcr: https://atlassian.chop.edu/confluence/spaces/IN/pages/212829257/Connecting+to+trino+with+srcr+dev+version
###' This is now the prod version, which means you: 
###' a) can include the HTTR information in the same config file
###' b) need to swap allow_post_connect for allow_config_code

## Start your argos session

source(Sys.getenv('PEDSNET_TRINO_HTTR'))


trino_session <- argos$new('trino_session')$init_session(db_src = srcr(Sys.getenv('PEDSNET_TRINO_CONFIG')),
                                                         base_dir = getwd(),
                                                         cdm_schema = 'pedsnet_dcc_v61',
                                                         vocabulary_schema = 'v61_vocabulary',
                                                         results_schema = 'rapid_research_glp1_v61',
                                                         cdm = 'pedsnet',
                                                         table_case = 'lower',
                                                         results_name_tag = 'exp',
                                                         retain_intermediates = TRUE)

## Source your cohort files (will eventually be an argos feature)
for (fn in list.files('code', '^cohorts|^cohort_.+\\.R', full.names = TRUE)){
  source(fn)
}
rm(fn)

### Handling multiple connections in one session
#postgres_session <- argos$new('postgres_session')$init_session(db_src = srcr(Sys.getenv('PEDSNET_POSTGRES_CONFIG')),
#                                                               base_dir = getwd(),
#                                                               cdm_schema = 'dcc_pedsnet',
#                                                               vocabulary_schema = 'vocabulary',
#                                                               results_schema = 'ssdqa_paper3',
#                                                               cdm = 'pedsnet',
#                                                               table_case = 'lower',
#                                                               results_name_tag = '',
#                                                               retain_intermediates = FALSE)

set_argos_default(trino_session)

## RPresto Namespace edits 
## https://atlassian.chop.edu/confluence/spaces/IN/pages/218695013/Use+New+Version+RPresto+1.4.7
.sqlCreateTableAs <-  function(con, name, sql, with = NULL, ...) {
  name <- DBI::dbQuoteIdentifier(con, name)
  DBI::SQL(paste0(
    "CREATE TABLE ", name, "\n",
    if (!is.null(with)) paste0(with, "\n"),
    "AS\n",
    sql
  ))
}

setMethod("sqlCreateTableAs", signature("PrestoConnection"), .sqlCreateTableAs)

assignInNamespace(
  ".compute_tbl_presto",
  function(x, name, temporary = FALSE, ..., cte = FALSE) {
    if (rlang::is_bare_character(x) || dbplyr::is.ident(x) || dbplyr::is.sql(x)) {
      name <- unname(name)
    }
    if (identical(cte, TRUE)) {
      if (inherits(x$lazy_query, "lazy_base_remote_query")) {
        stop(
          "No operations need to be computed. Aborting compute.",
          call. = FALSE
        )
      }
      con <- dbplyr::remote_con(x)
      # We need to speicify sql_options here so that use_presto_cte is passed to
      # db_sql_render correctly
      # (see https://github.com/tidyverse/dbplyr/issues/1394)
      sql <- dbplyr::db_sql_render(
        con = dbplyr::remote_con(x), sql = x,
        sql_options = dbplyr::sql_options(), use_presto_cte = FALSE
      )
      con@session$addCTE(name, sql, replace = TRUE)
    } else {
      sql <- dbplyr::db_sql_render(
        dbplyr::remote_con(x), x, use_presto_cte = TRUE
      )
      name <- dbplyr::db_compute(
        dbplyr::remote_con(x), name, sql, temporary = temporary, ...
      )
    }
    name
  }, ns='RPresto'
)