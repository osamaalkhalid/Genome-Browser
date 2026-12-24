# SQL text comes exclusively from the application. UI values are bound separately.
statement <- function(sql, ...) list(sql=sql,params=unname(list(...)))
genome_db <- file.path("database","genome.sqlite3")
sql_batch <- function(...) {
  if (!file.exists(genome_db)) stop("database/genome.sqlite3 bulunamadı. README kurulum adımlarını izleyin.")
  python <- Sys.which("python")
  if (!nzchar(python)) stop("Python 3 bulunamadı.")
  result <- tempfile(fileext=".json")
  on.exit(unlink(result),add=TRUE)
  payload <- jsonlite::toJSON(list(result=result,queries=list(...)),auto_unbox=TRUE,
                              null="null",digits=NA)
  con <- pipe(paste(shQuote(python),"-I database/query.py"),open="w")
  writeLines(base64enc::base64encode(charToRaw(enc2utf8(payload))),con)
  close(con)
  if(!file.exists(result)) stop("Genom veritabanı sorgulanamadı.")
  data <- jsonlite::read_json(result,simplifyVector=TRUE)
  lapply(data,function(tbl) {
    for (k in names(tbl)) {
      if (!length(tbl[[k]])) tbl[[k]] <- character(0)
      if (k %in% c("pos","start","end","depth","reads","variant_id","x","y"))
        tbl[[k]] <- as.integer(tbl[[k]])
      if (k %in% c("vaf","copies")) tbl[[k]] <- as.numeric(tbl[[k]])
      if (k=="hit") tbl[[k]] <- as.logical(tbl[[k]])
    }
    as.data.frame(tbl,stringsAsFactors=FALSE,check.names=FALSE)
  })
}
genome_query <- function(sql,...) sql_batch(data=statement(sql,...))$data

metadata <- sql_batch(
  donors=statement("SELECT donor FROM cohort ORDER BY donor"),
  options=statement("SELECT DISTINCT sample_id, effect FROM annotations ORDER BY annotation_id"),
  symbols=statement("SELECT DISTINCT symbol FROM annotations WHERE gene<>''"),
  clinical=statement("SELECT DISTINCT hgnc_symbol FROM clinical"),
  links=statement("SELECT * FROM links ORDER BY rowid"),
  cnv=statement("SELECT * FROM segments ORDER BY rowid"),
  sources=statement("SELECT name, filename, rows FROM sources ORDER BY rows DESC"),
  summary=statement("SELECT sqlite_version() AS version, count(*) AS records,
      count(DISTINCT donor) AS donors, count(DISTINCT sample_id) AS samples FROM annotations")
)
donor_ids <- metadata$donors$donor
sample_ids <- unique(metadata$options$sample_id)
gene_choices <- sort(metadata$symbols$symbol)
clinical_symbols <- sort(metadata$clinical$hgnc_symbol)
cnv <- metadata$cnv
links <- metadata$links
effects <- sort(unique(metadata$options$effect))

observations <- function(v) distinct(v, donor, sample_id, id, .keep_all = TRUE)
unique_events <- function(v) distinct(v, donor, id, .keep_all = TRUE)
scope_sql <- function(mode,method) {
  stopifnot(mode %in% c("base","full"),method %in% c("WGS","all"))
  paste("1=1",if(mode=="base") "AND effect<>'intron_variant'" else "",
        if(method=="WGS") "AND strategy='WGS'" else "")
}
sql_dataset <- function(mode,method) {
  where <- scope_sql(mode,method)
  data <- sql_batch(
    v=statement(paste("SELECT * FROM annotations WHERE",where,"ORDER BY annotation_id")),
    matches=statement(paste("SELECT c.* FROM clinical c WHERE EXISTS
      (SELECT 1 FROM annotations a WHERE a.donor=c.donor AND a.id=c.id AND a.gene=c.gene AND",
      where,") ORDER BY c.rowid")))
  data$v$annotation_id <- NULL
  data$events <- unique_events(data$v)
  data$obs <- observations(data$v)
  data
}

# Restrict by genomic interval, sample, read support and annotation in SQLite.
sql_search <- function(input) {
  where <- scope_sql(input$mode,input$method)
  clauses <- c(where,'"end">=?','pos<=?','depth>=?','100*vaf BETWEEN ? AND ?')
  params <- list(input$lo,input$hi,input$depth,input$vaf[1],input$vaf[2])
  keys <- c(scope="donor",sample="sample_id",chr="chr",effect="effect",kind="type")
  for(k in names(keys)) {
    value <- req(input[[k]])
    if(value!="*") {
      clauses <- c(clauses,paste0(keys[[k]],"=?"))
      params <- append(params,list(value))
    }
  }
  if (isTRUE(input$onlyHits)) clauses <- c(clauses,"hit=1")
  q <- toupper(trimws(input$query))
  if(startsWith(q,"=")) {
    clauses <- c(clauses,"symbol=? COLLATE NOCASE")
    params <- append(params,list(substring(q,2)))
  }
  sql <- paste("SELECT * FROM annotations WHERE",paste(clauses,collapse=" AND "))
  if(nzchar(q) && !startsWith(q,"=")) {
    sql <- paste0("WITH subset AS (",sql,") SELECT * FROM subset
       WHERE id=? OR (NOT EXISTS(SELECT 1 FROM subset WHERE id=?)
       AND instr(upper(gene||' '||symbol||' '||transcript||' '||id),?)>0)")
    params <- append(params,list(q,q,q))
  }
  sort_sql <- switch(req(input$orderBy),depth="depth DESC,",vaf="vaf DESC,",gene="symbol,", "")
  v <- sql_batch(data=list(sql=paste(sql,"ORDER BY",sort_sql,"annotation_id"),params=params))$data
  v$annotation_id <- NULL
  v
}

sql_scenarios <- function(scope) {
  x <- genome_query("WITH choices(mode,method) AS
    (VALUES('full','all'),('base','all'),('full','WGS'),('base','WGS'))
    SELECT mode,method,count(*) AS records,count(DISTINCT donor||':'||id) AS events,
           count(DISTINCT NULLIF(gene,'')) AS genes,
           (SELECT count(*) FROM clinical c WHERE (?='*' OR c.donor=?) AND EXISTS
             (SELECT 1 FROM annotations a WHERE a.donor=c.donor AND a.id=c.id AND a.gene=c.gene
               AND (choices.mode='full' OR a.effect<>'intron_variant')
               AND (choices.method='all' OR a.strategy='WGS'))) AS hits
    FROM choices JOIN annotations ON (mode='full' OR effect<>'intron_variant')
      AND (method='all' OR strategy='WGS') WHERE (?='*' OR donor=?)
    GROUP BY mode,method ORDER BY method='WGS',mode='base'",scope,scope,scope,scope)
  x %>% transmute(Küme=ifelse(mode=="full","Genişletilmiş","Orijinal"),
                  Teknik=ifelse(method=="all","WGS + WXS","WGS"),Anotasyon=records,
                  Mutasyon=events,Fark=events-events[mode=="base" & method=="all"],Gen=genes,ClinVar=hits)
}

