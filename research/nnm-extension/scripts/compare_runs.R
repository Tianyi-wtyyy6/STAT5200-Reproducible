# Compare independently executed checkpoints, bypassing timestamps and filesystem paths.
args <- commandArgs(TRUE)
stopifnot(length(args)==3L)
library(data.table)
read_manifest <- function(path) jsonlite::read_json(file.path(path,"run_manifest.json"))
a <- read_manifest(args[1]); b <- read_manifest(args[2]);stopifnot(a$fingerprint==b$fingerprint)
paths <- list.files(file.path(args[1],"checkpoints"))
stopifnot(identical(paths,list.files(file.path(args[2],"checkpoints"))))
rows <- lapply(paths,function(f) {
  read <- function(dir)readRDS(file.path(dir,"checkpoints",f))
  c1 <- read(args[1]); c2 <- read(args[2])
  x <- c1$result; y <- c2$result
  p <- x$pred[order(method,year)]; q <- y$pred[order(method,year)]
  g <- x$grid[order(fold,id)]; h <- y$grid[order(fold,id)]
  deviation <- function(u,v)if(length(u)==length(v) && length(u)>0 && all(is.finite(c(u,v))))max(abs(u-v)) else Inf
  data.table(case_id=x$case$id,case_status_identical=identical(c1$status,c2$status),
    chosen_identical=identical(x$selected$id,y$selected$id),
    mask_identical=isTRUE(all.equal(as.data.frame(x$masks),as.data.frame(y$masks),check.attributes=FALSE)),
    max_cv_mse_change=deviation(g$mse,h$mse),max_prediction_change=deviation(p$prediction,q$prediction),
    max_stage1_change=deviation(p$stage1,q$stage1),max_correction_change=deviation(p$correction,q$correction),
    all_stage_solutions_identical=identical(x$solutions,y$solutions),run_id=a$run_id)
})
res <- rbindlist(rows);fwrite(res,args[3])
stopifnot(all(res$case_status_identical & res$chosen_identical & res$mask_identical & res$all_stage_solutions_identical),
          max(res[,.(max_cv_mse_change,max_prediction_change,max_stage1_change,max_correction_change)])<=1e-10)
cat(nrow(res),"independently refitted cases agree. Maximum prediction change:",max(res$max_prediction_change),"\n")
