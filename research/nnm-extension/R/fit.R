method_ids <- c("Target_NNM","Size_TL","CV_TL")
grid_configs <- function(cfg,only=FALSE) {
  g <- lapply(if(only) "NO_TRANSFER" else unlist(cfg$branches),function(branch) {
    x <- if(branch=="NO_TRANSFER") data.table(r1=cfg$ratios,r2=NA_real_) else CJ(r1=cfg$ratios,r2=cfg$ratios)
    x[,branch:=branch]; x
  })
  g <- bind(g); g[,id:=sprintf("%s_w%.2f_m%s",branch,r1,ifelse(is.na(r2),"off",sprintf("%.2f",r2)))]
  g[]
}
safe_solve <- function(s,g,ratio,strict,cfg) {
  ctl <- cfg$solver
  at <- if(strict) ctl$strict_absolute else ctl$absolute
  rt <- if(strict) ctl$strict_relative else ctl$relative
  audit <- list()
  for(attempt in 1:2) {
    warning_msg <- character()
    fit <- tryCatch(withCallingHandlers(nnm_solve(s$q,s$b,s$constant,g$index,g$nr,g$nc,ratio,at,rt,
        if(attempt==1L) ctl$max_iter else ctl$retry_max_iter,if(attempt==1L) 1 else 0.5),
        warning=function(w){warning_msg<<-c(warning_msg,conditionMessage(w));invokeRestart("muffleWarning")}),
        error=function(e)list(x=rep(NA_real_,g$p),converged=FALSE,finite=FALSE,mode="error",message=conditionMessage(e)))
    ok <- isTRUE(fit$converged) && !length(warning_msg)
    info <- fit[setdiff(names(fit),"x")]
    info$attempt <- attempt; info$abs_tol <- at; info$rel_tol <- rt; info$ratio <- ratio
    info$status <- if(ok) "success" else if(attempt==1L) "retry" else "failed"
    info$warning <- pack(warning_msg)
    if(!ok && is.null(info$message)) info$message <- if(length(warning_msg)) pack(warning_msg) else "ADMM did not converge"
    audit[[attempt]] <- as.data.table(info)
    if(ok) return(list(x=fit$x,ok=TRUE,log=bind(audit)))
  }
  list(x=rep(NA_real_,g$p),ok=FALSE,log=bind(audit))
}
fit_config <- function(m,a,main_stats,aux_stats,r,strict,cfg) {
  transfer <- r$branch!="NO_TRANSFER"
  eta <- if(transfer) eta_for(r$branch,m$n,a$n) else 0
  s <- if(transfer) mix_stats(main_stats,aux_stats,eta) else main_stats
  first <- safe_solve(s,m$g,r$r1,strict,cfg)
  log1 <- first$log[,stage:=1L]
  if(transfer && first$ok) {
    # Only these target observations enter the second optimization.
    res <- m$z-first$x[m$ix]
    correction <- safe_solve(stats_of(m$ix,res,m$g$p),m$g,r$r2,strict,cfg)
    delta <- correction$x; log2 <- correction$log[,stage:=2L]; ok <- correction$ok
  } else {
    delta <- if(first$ok) numeric(m$g$p) else rep(NA_real_,m$g$p)
    log2 <- data.table(stage=2L,attempt=0L,status=if(transfer) "upstream_failure" else "disabled",
                       mode=if(transfer) "unavailable" else "nested_target_only",finite=first$ok)
    ok <- first$ok
  }
  list(B=first$x,D=delta,eta=eta,ok=ok,diag=bind(list(log1,log2)))
}
fold_masks <- function(cs,f,aux,g,tag) {
  m <- data.table(source="main",state=cs$target,role=c("target_train","target_holdout"),
                  years=c(pack(f$train),pack(f$test)),n=c(length(f$train),length(f$test)))
  if(!is.null(aux)) {
    a <- aux[year %in% g$years,.(years=pack(year),n=.N),by=state]
    a[,source:=if(g$identity) "Y0_pool" else state]; a[,role:="auxiliary_train"]; m <- bind(list(m,a))
  }
  m[,fold:=tag][]
}
run_fold <- function(cs,f,tag,precision,configs,visible,aux,states,cfg) {
  m <- main_fold(cs,f,visible,states,cfg)
  main_stats <- stats_of(m$ix,m$z,m$g$p)
  has_aux <- any(configs$branch!="NO_TRANSFER")
  a <- if(has_aux) aux_fold(m,aux,cs) else NULL
  aux_stats <- if(has_aux) stats_of(a$ix,a$z,m$g$p) else NULL
  strict <- precision=="strict"
  diag <- estimates <- solutions <- vector("list",nrow(configs))
  names(solutions) <- configs$id
  for(j in seq_len(nrow(configs))) {
    r <- configs[j]
    fit <- fit_config(m,a,main_stats,aux_stats,r,strict,cfg)
    d <- fit$diag
    d[, `:=`(id=r$id,branch=r$branch,eta=fit$eta,n_main=m$n,n_aux_used=if(fit$eta==0) 0L else a$n)]
    d[,stage_eta:=ifelse(stage==1L,eta,0)]
    d[stage==2L,n_aux_used:=0L]
    d[status %in% c("disabled","upstream_failure"),n_main:=0L]
    diag[[j]] <- d
    estimates[[j]] <- data.table(id=r$id,branch=r$branch,r1=r$r1,r2=r$r2,eta=fit$eta,
      n_main=m$n,n_aux_used=if(fit$eta==0) 0L else a$n,year=f$test,
      stage1=m$center+m$scale*fit$B[m$pred_ix],correction=m$scale*fit$D[m$pred_ix],
      prediction=m$center+m$scale*(fit$B[m$pred_ix]+fit$D[m$pred_ix]),ok=fit$ok)
    solutions[[j]] <- list(B=fit$B,D=fit$D)
  }
  es <- bind(estimates); es[, `:=`(fold=tag,precision=precision)]
  di <- bind(diag); di[, `:=`(fold=tag,precision=precision,nr=m$g$nr,nc=m$g$nc,center=m$center,scale=m$scale,
                              scale_fallback=m$fallback)]
  ws <- bind(lapply(unique(configs$branch),function(br) {
    e <- if(br=="NO_TRANSFER") 0 else eta_for(br,m$n,a$n)
    w <- data.table(source="main",source_n=m$n,weight=1-e,branch=br,eta=e)
    if(e>0) w <- bind(list(w,data.table(source=names(a$counts),source_n=as.integer(a$counts),
                              weight=e*as.numeric(a$counts)/a$n,branch=br,eta=e)))
    stopifnot(all(w$weight>=0),abs(sum(w$weight)-1)<1e-12,abs(sum(w$weight[w$source!="main"])-e)<1e-12)
    w
  }))
  ws[, `:=`(fold=tag,stage=1L)]
  list(est=es,diag=di,solutions=solutions,weights=ws,masks=fold_masks(cs,f,if(has_aux)aux else NULL,m$g,tag),
       geometry=m$g,center=m$center,scale=m$scale)
}
choose_configs <- function(scores,cfg,only) {
  cols <- c("id","branch","r1","r2")
  pool <- scores[,.(n_planned=sum(n_planned),n_scored=sum(n_scored),sse=if(all(is.finite(sse)))sum(sse) else NA_real_,
                    mean_eta=weighted.mean(eta,n_planned)),by=cols]
  pool[,mse:=sse/n_planned]
  methods <- if(only) method_ids[1] else method_ids
  selected <- lapply(methods,function(method) {
    cand <- switch(method,Target_NNM=pool[branch=="NO_TRANSFER"],Size_TL=pool[branch=="SAMPLE_SIZE"],CV_TL=pool)
    cand <- cand[n_planned==n_scored & is.finite(mse)]
    if(!nrow(cand)) return(data.table(method=method,id=NA_character_,status="no_complete_candidate"))
    best <- min(cand$mse)
    tied <- cand[mse<=best+cfg$tie_relative_mse*max(1,best)][order(mean_eta,-r1,-r2,branch,na.last=TRUE)]
    ans <- copy(tied[1]); ans[, `:=`(method=method,status="selected",min_mse=best,tie_count=nrow(tied))]; ans
  })
  list(selected=bind(selected),pool=pool)
}
run_case <- function(cs,visible,aux,states,cfg,only=FALSE) {
  configs <- grid_configs(cfg,only)
  fs <- inner_blocks(cs,cfg)
  all_runs <- list(); scores <- cells <- list()
  for(j in seq_along(fs)) {
    f <- fs[[j]]; tag <- paste0("inner_",j)
    run <- run_fold(cs,f,tag,"grid",configs,visible,aux,states,cfg)
    est <- copy(run$est)
    # Scores are joined only after fitting and prediction for this mask are complete.
    labels <- visible[match(f$test,year),.(year,observed=cigsale)]
    est <- merge(est,labels,by="year",sort=FALSE)
    est[,squared_error:=(observed-prediction)^2]; cells[[j]] <- est
    scores[[j]] <- est[,.(eta=eta[1],n_planned=.N,n_scored=sum(ok & is.finite(squared_error)),
      sse=if(all(ok))sum(squared_error) else NA_real_,mse=if(all(ok))mean(squared_error) else NA_real_,
      validation_years=pack(sort(year)),training_years=pack(f$train),status=if(all(ok))"success" else "failed"),
      by=.(fold,id,branch,r1,r2)]
    all_runs[[paste0(tag,"_grid")]] <- run
  }
  scores <- bind(scores); choices <- choose_configs(scores,cfg,only)
  sel <- choices$selected
  chosen <- configs[id %in% sel$id]
  predictions <- list(); sensitivity <- list()
  if(nrow(chosen)) {
    for(j in seq_along(fs)) {
      tag <- paste0("inner_",j)
      all_runs[[paste0(tag,"_strict")]] <- run_fold(cs,fs[[j]],tag,"strict",chosen,visible,aux,states,cfg)
    }
    f <- cs[c("train","test","last")]
    for(prec in c("nominal","strict")) all_runs[[paste0("outer_",prec)]] <- run_fold(cs,f,"outer",prec,chosen,visible,aux,states,cfg)
    for(key in c(paste0("inner_",seq_along(fs)),"outer")) {
      loose <- all_runs[[paste0(key,if(key=="outer")"_nominal" else "_grid")]]$est
      tight <- all_runs[[paste0(key,"_strict")]]$est
      comp <- merge(loose,tight,by=c("id","year"),suffixes=c("_ordinary","_strict"))
      sensitivity[[key]] <- comp[,.(fold=key,n=.N,max_abs_prediction_change=max(abs(prediction_strict-prediction_ordinary)),
        max_abs_stage1_change=max(abs(stage1_strict-stage1_ordinary)),ok=all(ok_ordinary & ok_strict)),by=id]
    }
    final <- all_runs$outer_strict
    m <- main_fold(cs,f,visible,states,cfg)
    ix <- coord(m$g,cs$target,m$g$years)
    for(j in seq_len(nrow(sel[status=="selected"]))) {
      row <- sel[status=="selected"][j]; fit <- final$solutions[[row$id]]
      e <- final$est[id==row$id]
      predictions[[row$method]] <- data.table(method=row$method,year=m$g$years,stage1=m$center+m$scale*fit$B[ix],
        correction=m$scale*fit$D[ix],prediction=m$center+m$scale*(fit$B[ix]+fit$D[ix]),center=m$center,
        scale=m$scale,id=row$id,eta=e$eta[1],n_main=m$n,n_aux_used=e$n_aux_used[1],ok=all(e$ok))
    }
  }
  for(j in seq_len(nrow(sel[status!="selected"]))) {
    failed <- sel[status!="selected"][j]
    predictions[[failed$method]] <- unavailable_path(cs,failed$method)
  }
  pieces <- function(field) bind(lapply(all_runs,`[[`,field))
  list(case=cs,selected=sel,pooled=choices$pool,grid=scores,inner_cells=bind(cells),pred=bind(predictions),
       diagnostics=pieces("diag"),sensitivity=bind(sensitivity),weights=unique(pieces("weights")),
       masks=unique(pieces("masks")),solutions=lapply(all_runs,function(x)x[c("geometry","center","scale","solutions")]))
}


unavailable_path <- function(cs,methods) {
  p <- CJ(method=methods,year=cs$first:cs$last)
  p[, `:=`(stage1=NA_real_,correction=NA_real_,prediction=NA_real_,center=NA_real_,scale=NA_real_,
           id=NA_character_,eta=NA_real_,n_main=length(cs$train),n_aux_used=NA_integer_,ok=FALSE)]
  p
}
