# Run from the app directory with Rscript checks.R
source("global.R",encoding="UTF-8")
source("server.R",encoding="UTF-8")
counts <- genome_query("SELECT mode,method,sum(records) AS entries,sum(events) AS events,
                        sum(observations) AS obs FROM scenario_counts GROUP BY mode,method
                        ORDER BY method='WGS',mode='base'")
stopifnot(all(counts$entries==c(48939,18685,48553,18366)),
          all(counts$events==c(16772,11174,16762,11165)),counts$obs[1]==16822,
          length(donor_ids)==3,nrow(metadata$sources)==10)
full <- sql_dataset("full","all")
stopifnot(all(between(full$v$vaf,0,1)),nrow(full$matches)==6,n_distinct(full$matches$variant_id)==5)
session <- MockShinySession$new()
withReactiveDomain(session, {
  research_server(session$input,session$output,session,list(name="test",role="researcher"),function(...) list(ok=TRUE))
  session$setInputs(lo=1,hi=max(chr_sizes),compareUnit="donor",diffKind="diff",diffSearch="",mode="full",method="all",scope="*",page="home",unit="gene",
    matrixMode="coding",topN=10,focus="*",zoom=5,effects=defaults,window=c(0,100),
    svType="*",chr="*",effect="*",kind="*",sample="*",orderBy="pos",depth=0,
    vaf=c(0,100),query="",onlyHits=FALSE,symbol="*",targetGene="KRAS")
  check_outputs <- function(ids) for (id in ids) {
    cat(id," ")
    stopifnot(!is.null(session$getOutput(id)))
  }
  check_outputs(c("scenarios","pairedView","metrics","bars","ring","comparison","qc","audit","geneMatrix","overlap",
    "spectrum","mapTitle","track","linkTable","count","rows","position","evidence",
    "geneSummary","geneTable","matches","clinicalCount"))
  session$setInputs(demo=1)
  stopifnot(session$getOutput("diffCount")=="5.598 karşılaştırma kaydı")
  check_outputs(c("diffRows","diffSummary"))
  session$setInputs(diffKind="both")
  stopifnot(session$getOutput("diffCount")=="11.174 karşılaştırma kaydı")
  session$setInputs(compareUnit="sample",diffKind="diff")
  stopifnot(session$getOutput("diffCount")=="5.603 karşılaştırma kaydı")
  session$setInputs(detailPick=1)
  session$setInputs(pin=1)
  stopifnot(session$getOutput("diffCount")=="0 karşılaştırma kaydı")
  session$setInputs(unpin=1)
  session$setInputs(lo=25398284,hi=25398284,chr="12")
  stopifnot(grepl("2 mutasyon",session$getOutput("count")))
  session$setInputs(lo=1,hi=max(chr_sizes),chr="*")
  config_path <- isolate(session$getOutput("config"))
  settings <- jsonlite::read_json(config_path,simplifyVector=TRUE)
  stopifnot(settings$mode=="full",settings$method=="all",settings$depth==0)
  session$setInputs(restoreConfig=data.frame(datapath=config_path,size=file.size(config_path)))
  session$setInputs(query="=KRAS",page="records")
  stopifnot(grepl("16 kayıt · 3 mutasyon",session$getOutput("count"),fixed=TRUE))
  session$setInputs(page="map",focus="12",layers=c("cn","sv","snv"),effects=NULL)
  stopifnot(grepl("0 mutasyon",session$getOutput("mapTitle")))
  session$setInputs(query="",mode="base",method="WGS",scope="DO32887",effects=defaults,unit="id")
  check_outputs(c("metrics","qc","geneMatrix","overlap","spectrum","track","geneSummary","rows"))
  session$setInputs(depth=900)
  stopifnot(grepl("0 kayıt",session$getOutput("count")))
  session$close()
})
cat("\nOK\n")

# Exercise the actual login boundary using an isolated temporary credential.
storage_dir <- tempfile()
password <- paste0("temporary-",basename(storage_dir))
login_test <- function(setup) {
  s <- MockShinySession$new()
  withReactiveDomain(s,{
    server(s$input,s$output,s)
    s$setInputs(username="admin",enter=0L)
    stopifnot(!grepl("Donör karşılaştırması",s$getOutput("workspace")$html))
    s$setInputs(pass=paste0(password,"x"),confirm=password,enter=1L)
    stopifnot(nzchar(s$getOutput("loginError")))
    s$setInputs(pass=password,confirm=if(setup) password else NULL,enter=2L)
    stopifnot(grepl("Donör karşılaştırması",s$getOutput("workspace")$html))
    s$setInputs(settings=1L,prefTab="log",logEvent="*",logQuery="")
    stopifnot(grepl("admin",s$getOutput("accounts")$html),grepl("admin",s$getOutput("auditRows")$html))
    s$setInputs(page="records",scope="*",mode="full",method="all",query="KRAS",chr="*",
      noteScope="open",noteSearch="",notebook=1L,lo=1,hi=max(chr_sizes),depth=0,vaf=c(0,100),
      sample="*",effect="*",kind="*",orderBy="pos",onlyHits=FALSE,
      targetGene="KRAS",symbol="*",focus="*",zoom=5,window=c(0,100),effects=defaults,
      layers=c("cn","sv","snv"),svType="*")
    s$setInputs(noteTitle="Example",noteBody="my notes",saveNote=1L)
    stopifnot(grepl("my notes",s$getOutput("noteList")$html))
    id <- if(setup) 1L else 2L
    s$setInputs(noteAction=list(action="edit",id=id))
    s$setInputs(noteTitle="Edited",noteBody="Private entry",saveNote=2L)
    stopifnot(grepl("Private entry",s$getOutput("noteList")$html))
    s$setInputs(noteAction=list(action="pin",id=id))
    s$setInputs(noteAction=list(action="archive",id=id))
    s$setInputs(noteScope="archive")
    stopifnot(grepl("Geri al",s$getOutput("noteList")$html))
    s$setInputs(noteAction=list(action="open",id=id))
    s$close()
  })
}
login_test(TRUE)
login_test(FALSE)

cat("Login OK\n")
