#!/usr/bin/env Rscript
argv <- commandArgs(trailingOnly=TRUE)
arg <- function(flag,default=NULL) {
  ix <- match(flag,argv)
  if(is.na(ix)) return(default)
  if(ix==length(argv)) stop("Missing value for ",flag)
  argv[ix+1L]
}
ext <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
root <- normalizePath(arg("--source-root",file.path(ext,"../STAT5200/exports/reproducibility_2026-11-16/STAT5200_Reproducible")))
out_arg <- arg("--out",file.path(ext,"runs","prop99_final"))
expanded <- normalizePath(out_arg,mustWork=FALSE)
if(startsWith(paste0(normalizePath(dirname(expanded),mustWork=FALSE),"/"),paste0(root,"/"))) stop("Output must be outside the frozen source")
dir.create(expanded,recursive=TRUE,showWarnings=FALSE)
out <- normalizePath(expanded)
stopifnot(out!=root,!startsWith(paste0(out,"/"),paste0(root,"/")),out!=ext)
phase <- match.arg(arg("--phase","all"),c("all","fits","report"))
library(data.table)
setDTthreads(1L)
Sys.setenv(OPENBLAS_NUM_THREADS="1",OMP_NUM_THREADS="1",MKL_NUM_THREADS="1")
source(file.path(ext,"R/design.R")); source(file.path(ext,"R/fit.R"))
cfg <- yaml::read_yaml(file.path(ext,"config/experiment.yml"))
workers <- as.integer(arg("--workers",cfg$workers)); stopifnot(is.finite(workers),workers>=1)
utc <- function() format(Sys.time(),"%Y-%m-%dT%H:%M:%SZ",tz="UTC")
log_event <- function(txt) {
  line <- paste(utc(),txt)
  cat(line,"\n"); cat(line,"\n",file=file.path(out,"execution.log"),append=TRUE)
}
log_event(paste("Invocation",pack(argv)))
A <- audit_inputs(root,cfg,out)
baseline <- file.path(root,"results",cfg$baseline_run)
plan <- make_cases(A$states,cfg,baseline); cases <- plan$cases
fwrite(plan$deletion,file.path(out,"prespecified_donor_deletion.csv"))
registry <- bind(lapply(cases,function(s)data.table(case_id=s$id,task=s$task,target=s$target,variant=s$variant,
  first=s$first,last=s$last,train_years=pack(s$train),test_years=pack(s$test),aux_states=pack(s$aux),
  n_aux_states=length(s$aux),hankel_rows=if(s$task=="treated")NA_integer_ else geometry(s,s$last,A$states,cfg)$nr)))
fwrite(registry,file.path(out,"case_registry.csv"))
core_files <- c("run_nnm_extensions.R","config/experiment.yml","R/design.R","R/fit.R","src/solver.cpp")
core <- setNames(vapply(file.path(ext,core_files),file_sha,""),core_files)
pkgs <- c("Rcpp","RcppArmadillo","data.table","yaml","digest","jsonlite","ggplot2")
versions <- setNames(vapply(pkgs,function(p)as.character(packageVersion(p)),""),pkgs)
fingerprint <- digest::digest(list(core,unname(A$hashes$sha256),R.version.string,versions),algo="sha256")
cpdir <- file.path(out,"checkpoints")
dir.create(cpdir,showWarnings=FALSE)
manifest_path <- file.path(out,"run_manifest.json")
previous <- if(file.exists(manifest_path)) jsonlite::read_json(manifest_path) else list()
if(!is.null(previous$fingerprint) && previous$fingerprint!=fingerprint) stop("Inputs or solver changed. Choose a new output directory.")
manifest <- list(run_id=paste0("nnm_",substr(fingerprint,1,16)),fingerprint=fingerprint,author=cfg$author,
  started_utc=if(is.null(previous$started_utc))utc() else previous$started_utc,
  source_root=root,output_root=out,extension_root=ext,baseline_run=cfg$baseline_run,
  drive_root=cfg$reference_drive_folder,drive_archive=cfg$archive_drive_folder,
  data_source=cfg$panel_file,data_sha256=A$hashes[path==cfg$panel_file,sha256],raw_sha256=cfg$raw_sha256,
  baseline_policy="Import only individual case/methods that pass the frozen registry, pool, outcome and year audit",
  methods_source="Equations (4.2)-(4.5) and Algorithm 2 as specified in the supplied experiment brief",
  r=R.version.string,dependencies=as.list(versions),core_file_hashes=as.list(core),config=cfg,
  workers=workers,seed=5200,stage="fitting",resume_unit="one case, keyed by computation fingerprint")
write_manifest <- function() jsonlite::write_json(manifest,manifest_path,auto_unbox=TRUE,pretty=TRUE,digits=16,na="null")
write_manifest()
file.copy(file.path(ext,"config/experiment.yml"),file.path(out,"experiment.yml"),overwrite=TRUE)
Rcpp::sourceCpp(file.path(ext,"src/solver.cpp"),cacheDir=file.path(tempdir(),"prop99_cpp"))
writeLines(c(capture.output(sessionInfo()),"",paste("C++ compiler:",system2(file.path(R.home("bin"),"R"),c("CMD","config","CXX17"),stdout=TRUE))),
           file.path(out,"sessionInfo.txt"))
set.seed(5200)
run_one <- function(cs) {
  path <- file.path(cpdir,paste0(cs$id,".rds"))
  if(file.exists(path)) {
    old <- readRDS(path)
    if(!identical(old$fingerprint,fingerprint)) stop("Checkpoint fingerprint mismatch: ",cs$id)
    if(old$status=="success" || phase=="report") return(paste(cs$id,"reused",old$status))
  }
  if(phase=="report") stop("Missing checkpoint ",cs$id)
  started <- utc(); t0 <- proc.time()[["elapsed"]]
  result <- tryCatch({
    ans <- run_case(cs,seal_main(A$panel,cs),seal_aux(A$panel,cs,cfg),A$states,cfg)
    ans <- score_completed(ans,cs,A$panel)
    ok <- nrow(ans$selected)==3L && all(ans$selected$status=="selected") &&
      length(unique(ans$pred$method))==3L && all(ans$pred$ok)
    list(status=if(ok)"success" else "partial",reason=if(ok)"" else "Check selected candidate or refit status",result=ans)
  },error=function(e) {
    why <- conditionMessage(e)
    # A broken transfer fit must leave independently estimable target-only results intact.
    solo <- tryCatch(run_case(cs,seal_main(A$panel,cs),stop("Target-only accessed donors"),A$states,cfg,only=TRUE),
                     error=function(err)NULL)
    missing <- if(is.null(solo)) method_ids else method_ids[-1]
    if(is.null(solo)) solo <- list(case=cs)
    solo$selected <- bind(list(solo$selected,data.table(method=missing,id=NA_character_,status="case_failure")))
    solo$pred <- bind(list(solo$pred,unavailable_path(cs,missing)))
    list(status=if(length(missing)==3L) "failed" else "partial",
         reason=why,result=score_completed(solo,cs,A$panel))
  })
  result$started_utc <- started; result$finished_utc <- utc(); result$seconds <- proc.time()[["elapsed"]]-t0
  result$fingerprint <- fingerprint; atomic_rds(result,path)
  paste(cs$id,result$status,sprintf("%.2fs",result$seconds),result$reason)
}
groups <- list(california=cases[1:3],pseudo=Filter(function(x)x$task=="donor_validation",cases),
               treated=Filter(function(x)x$task=="treated",cases),robustness=Filter(function(x)x$task=="robustness",cases))
for(group in names(groups)) {
  log_event(paste("Begin",group))
  cluster_size <- if(.Platform$OS.type=="windows" || group=="california") 1L else workers
  # Small batches give the log a durable, near-real-time record during the long group.
  group_cases <- groups[[group]]
  for(batch in split(group_cases,ceiling(seq_along(group_cases)/cluster_size))) {
    messages <- parallel::mclapply(batch,run_one,mc.cores=if(.Platform$OS.type=="windows")1L else min(cluster_size,length(batch)),
                                    mc.set.seed=FALSE)
    for(msg in messages) {if(inherits(msg,"try-error")) stop(as.character(msg)); log_event(msg)}
  }
}
manifest$stage <- "fits_saved"; write_manifest()
if(phase!="fits") {
  source(file.path(ext,"R/checks.R")); source(file.path(ext,"R/outputs.R")); source(file.path(ext,"R/report.R"))
  checkpoints <- lapply(cases,function(cs)readRDS(file.path(cpdir,paste0(cs$id,".rds"))))
  names(checkpoints) <- vapply(cases,`[[`,"","id")
  log_event("Start numerical, support and sealed-label checks")
  checks <- run_checks(A,cases,checkpoints,cfg,ext,out)
  log_event("Assemble case-matched baselines and independent evaluation tables")
  produce_outputs(A,cases,checkpoints,cfg,baseline,out)
  log_event("Generate English figures, tables and LaTeX fragments")
  render_report(out,cfg)
  writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
  oracle_file <- file.path(out,"independent_hankel.json")
  if(file.exists(oracle_file)) manifest$independent_solver <- jsonlite::read_json(oracle_file)[c("python","numpy","cvxpy","clarabel")]
  manifest$report_environment <- jsonlite::read_json(file.path(out,"report","build_info.json"))
  manifest$baseline_matches <- as.list(table(fread(file.path(out,"baseline_match_audit.csv"))$status))
  manifest$finished_utc <- utc(); manifest$checks <- as.list(table(checks$status))
  manifest$case_status <- as.list(table(vapply(checkpoints,`[[`,"","status")))
  manifest$stage <- if(all(checks$status %in% c("pass","optional_unavailable")) &&
    all(vapply(checkpoints,`[[`,"","status")=="success") && is.null(manifest$baseline_matches$excluded)) "complete" else "completed_with_exceptions"
  files <- list.files(ext,pattern="\\.(R|cpp|py|yml|tex|md)$",recursive=TRUE)
  files <- files[grepl("^(R/|src/|config/|scripts/|templates/|README|run_nnm)",files)]
  manifest$delivery_code_sha256 <- as.list(setNames(vapply(file.path(ext,files),file_sha,""),files))
  write_manifest(); log_event(paste("Finished",manifest$stage))
}
