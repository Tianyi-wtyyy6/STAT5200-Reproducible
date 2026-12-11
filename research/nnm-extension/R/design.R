# The frozen CSV controls state IDs, ordering and the year coordinate system.
pack <- function(x) paste(x, collapse="|")
bind <- function(x) data.table::rbindlist(x, fill=TRUE, use.names=TRUE)
atomic_rds <- function(x, path) {
  tmp <- tempfile(tmpdir=dirname(path))
  saveRDS(x,tmp)
  stopifnot(file.rename(tmp,path))
}
file_sha <- function(x) digest::digest(file=x,algo="sha256",serialize=FALSE)
audit_inputs <- function(root,cfg,out) {
  rr <- file.path("results",cfg$baseline_run)
  required <- c("run_all.R","R/data.R","R/models.R","R/experiments.R","R/checks.R","scripts/run_fresh.R",
    "scripts/verify_reproduction.R","config/project.yml","renv.lock","README.md","data/raw/smoking.rda",
    cfg$panel_file,"data/processed/panel.rds","data/processed/state_id_mapping.csv",
    file.path(rr,paste0(c("annual_estimates","effect_summary","validation_predictions","validation_case_metrics",
                          "spec_registry","T3_methods","T4_validation","donor_pool_members","donor_weights"),".csv")))
  stopifnot(all(file.exists(file.path(root,required))))
  hashes <- data.table(path=required,sha256=vapply(file.path(root,required),file_sha,""))
  sums <- readLines(file.path(root,"SHA256SUMS"))
  hashes[,frozen_sha256:=substr(sums[match(path,sub("^[0-9a-f]{64}  ","",sums))],1,64)]
  fwrite(hashes,file.path(out,"input_hashes.csv"))
  stopifnot(all(hashes$sha256==hashes$frozen_sha256),
            hashes[path=="data/raw/smoking.rda",sha256]==cfg$raw_sha256)
  p <- fread(file.path(root,cfg$panel_file))
  ids <- fread(file.path(root,"data/processed/state_id_mapping.csv"))
  pr <- readRDS(file.path(root,"data/processed/panel.rds"))
  env <- new.env(); load(file.path(root,"data/raw/smoking.rda"),envir=env)
  raw <- as.data.table(env$smoking)
  ca <- cfg$target
  years <- seq.int(cfg$first_year,cfg$last_year)
  orig <- raw[p,on=.(state,year),x.cigsale]
  audit <- data.table(check=c("states","years","state_years","nonfinite_cigsale","California IDs","candidate controls",
                               "frozen row order","frozen column order","CSV vs RDS maximum sales difference",
                               "CSV vs raw maximum sales difference","balanced 1970-2000"),
    value=c(uniqueN(p$state),uniqueN(p$year),uniqueN(p,by=c("state","year")),sum(!is.finite(p$cigsale)),
      nrow(ids[state==ca]),sum(ids$state!=ca),as.integer(identical(p$state,rep(ids$state,each=length(years))) &&
           identical(p$state_id,rep(ids$state_id,each=length(years)))),as.integer(identical(names(p),names(pr))),
      max(abs(p$cigsale-pr$cigsale)),max(abs(p$cigsale-orig)),as.integer(identical(p$year,rep(years,nrow(ids))))),
    expected=c(39,31,1209,0,1,38,1,1,0,0,1))
  audit[,pass:=abs(value-expected)<1e-10]
  fwrite(audit,file.path(out,"data_audit.csv")); stopifnot(all(audit$pass),nrow(p)==1209L,
    identical(ids$state_id,sort(unique(p$state_id))),identical(pr$year,p$year),identical(pr$state,p$state))
  fwrite(ids,file.path(out,"state_id_mapping.csv"))
  list(panel=p[,.(state,year,cigsale)],states=ids$state,hashes=hashes)
}
make_cases <- function(states,cfg,baseline) {
  C <- cfg$target; donors <- setdiff(states,C); first <- cfg$first_year; post <- cfg$intervention:cfg$last_year
  pre <- first:(cfg$intervention-1L)
  make <- function(id,task,target,start,train,test,aux,variant="main",small=FALSE) {
    list(id=id,task=task,target=target,first=start,train=train,test=test,aux=aux,variant=variant,small=small,
         last=if (task=="treated") cfg$last_year else max(test))
  }
  weights <- fread(file.path(baseline,"donor_weights.csv"))
  wm <- cfg$donor_deletion_method
  wd <- weights[case_id=="CA_main" & method==wm][order(-weight,donor)]
  stopifnot(nrow(wd)==length(donors),all(wd$train_start==first),all(wd$train_end==max(pre)))
  top <- wd$donor[1]
  real <- make("CA_main","policy",C,first,pre,post,donors)
  ca_folds <- lapply(seq_along(cfg$ca_pre_blocks),function(j) {
    z <- unlist(cfg$ca_pre_blocks[[j]]); make(paste0("CA_pre_",j),"ca_validation",C,first,first:(z[1]-1L),z[1]:z[2],donors)
  })
  pseudo <- lapply(donors,function(s) make(paste0("donor_",gsub(" ","_",s)),"donor_validation",s,first,pre,post,setdiff(donors,s)))
  treated <- lapply(cfg$treated_blocks,function(block) {
    v <- seq.int(block[[1]],block[[2]])
    make(paste0("treated_",v[1]),"treated",C,first,setdiff(post,v),v,states)
  })
  st <- cfg$short_history_start
  variants <- list(make("CA_short","robustness",C,st,st:max(pre),post,donors,"short_history"),
                   make("CA_small_L","robustness",C,first,pre,post,donors,"small_L",TRUE),
                   make("CA_drop_donor","robustness",C,first,pre,post,setdiff(donors,top),paste0("drop_",top)))
  list(cases=c(list(real),ca_folds,pseudo,treated,variants), deletion=wd[1,.(method,donor,weight,train_start,train_end)])
}
inner_blocks <- function(cs,cfg) {
  x <- cs$train
  if (cs$task=="treated") {
    k <- cfg$treated_inner_block_size
    tail_years <- tail(sort(x),2*k)
    return(lapply(split(tail_years,rep(1:2,each=k)),function(v)list(train=setdiff(x,v),test=v,last=cs$last)))
  }
  if (length(x)<cfg$minimum_prefix) stop("Insufficient target prefix for the prespecified inner blocks")
  k <- if(length(x)>=cfg$prefix_threshold) cfg$long_block else cfg$short_block
  year_blocks <- split(tail(x,2*k),rep(1:2,each=k))
  lapply(year_blocks,function(v)list(train=x[x<v[1]],test=v,last=max(v)))
}
# Outer labels stay in the panel owned by the scoring caller. Fitting receives
# only the year's design and the observations allowed by the outer training mask.
seal_main <- function(panel,cs) panel[state==cs$target & year %in% cs$train,.(state,year,cigsale)]
seal_aux <- function(panel,cs,cfg) {
  if(cs$task=="treated")
    return(panel[state!=cs$target | year<cfg$intervention,.(state,year,cigsale)])
  panel[state %in% cs$aux & year>=cs$first & year<=cs$last,.(state,year,cigsale)]
}
geometry <- function(cs,last,states,cfg) {
  yy <- cs$first:last
  if(cs$task=="treated") {
    nr <- length(states); nc <- length(yy)
    return(list(nr=nr,nc=nc,p=nr*nc,index=seq_len(nr*nc)-1L,years=yy,states=states,identity=TRUE))
  }
  nr <- if(cs$small) max(2L,length(yy)%/%cfg$small_L_divisor) else (length(yy)+1L)%/%2L
  nc <- length(yy)-nr+1L
  list(nr=nr,nc=nc,p=length(yy),index=as.integer(outer(seq_len(nr),seq_len(nc),"+")-2L),
       years=yy,states=states,identity=FALSE)
}
coord <- function(g,state,year) {
  time <- match(year,g$years)
  if(g$identity) (time-1L)*g$nr+match(state,g$states) else time
}
main_fold <- function(cs,f,visible,states,cfg) {
  stopifnot(!length(intersect(f$train,f$test)),all(f$train %in% cs$train))
  obs <- visible[year %in% f$train]
  stopifnot(nrow(obs)==length(f$train),all(is.finite(obs$cigsale)))
  g <- geometry(cs,f$last,states,cfg)
  center <- if(g$identity) 0 else mean(obs$cigsale)
  scale <- if(g$identity) cfg$treated_divisor else sd(obs$cigsale)
  fallback <- !is.finite(scale) || scale<=0
  if(fallback) scale <- cfg$scale_fallback
  list(g=g,ix=coord(g,obs$state,obs$year),z=(obs$cigsale-center)/scale,center=center,scale=scale,
       fallback=fallback,n=nrow(obs),pred_ix=coord(g,cs$target,f$test),train=f$train,test=f$test)
}
aux_fold <- function(main,aux,cs) {
  v <- aux[year %in% main$g$years]
  stopifnot(all(is.finite(v$cigsale)),nrow(v)>0)
  if(main$g$identity) {
    stopifnot(!any(v$state==cs$target & v$year %in% c(cs$train,cs$test)))
  } else stopifnot(!cs$target %in% v$state, setequal(unique(v$state),cs$aux))
  list(ix=coord(main$g,v$state,v$year),z=(v$cigsale-main$center)/main$scale,
       counts=if(main$g$identity) c("Y0_pool"=nrow(v)) else table(factor(v$state,levels=cs$aux)),n=nrow(v))
}
stats_of <- function(ix,z,p) {
  stopifnot(length(ix)==length(z),all(is.finite(z)),all(ix>=1 & ix<=p))
  sums <- rowsum(z,ix,reorder=FALSE)
  b <- numeric(p); b[as.integer(rownames(sums))] <- sums[,1]
  list(q=tabulate(ix,nbins=p)/length(z),b=b/length(z),constant=mean(z^2))
}
mix_stats <- function(m,a,eta) Map(function(x,y)(1-eta)*x+eta*y,m,a)
eta_for <- function(branch,n,na) {
  if(branch=="NO_TRANSFER") return(0)
  if(branch=="SAMPLE_SIZE") return(na/(n+na))
  as.numeric(branch)
}

score_completed <- function(result,cs,panel) {
  # Invoked only after CV and strict refits. Unobserved Y(1) coordinates have no labels.
  p <- result$pred
  if(!nrow(p)) return(result)
  if(cs$task=="treated") p <- p[year %in% cs$test]
  truth <- panel[state==cs$target & year %in% unique(p$year),.(year,observed=cigsale)]
  p <- merge(p,truth,by="year",sort=FALSE)
  p[,role:=ifelse(year %in% cs$test,"evaluation","training")]
  if(cs$task %in% c("policy","robustness")) p[,gap:=observed-prediction] else p[,error:=observed-prediction]
  result$pred <- p
  result
}
