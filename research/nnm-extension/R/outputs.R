import_baselines <- function(A,cases,baseline,cfg) {
  read <- function(stem) fread(file.path(baseline,paste0(stem,".csv")))
  reg <- read("spec_registry"); pools <- read("donor_pool_members"); annual <- read("annual_estimates")
  val <- read("validation_predictions"); metrics <- read("validation_case_metrics"); effects <- read("effect_summary")
  t3 <- read("T3_methods"); t4 <- read("T4_validation")
  ans <- audit <- list()
  for(cs in Filter(function(x)x$task %in% c("policy","ca_validation","donor_validation"),cases)) {
    wanted <- if(cs$task=="policy") c("SCM_ADH","SCM_OUTCOME","DID") else c("SCM_OUTCOME","DID")
    src <- if(cs$task=="policy") annual else val
    req <- if(cs$task=="policy") cs$first:cs$last else cs$test
    for(m in wanted) {
      r <- reg[case_id==cs$id & method==m]; d <- src[case_id==cs$id & method==m][order(year)]
      reasons <- character()
      check <- function(ok,reason) if(!isTRUE(ok)) reasons <<- c(reasons,reason)
      check(nrow(r)==1L,"missing or duplicate registry row")
      if(nrow(r)==1L) {
        check(r$run_id==cfg$baseline_run && r$data_hash==cfg$raw_sha256,"version or raw hash mismatch")
        check(r$target==cs$target,"target mismatch")
        check(identical(cs$train,seq.int(r$train_start,r$train_end)) && r$n_train==length(cs$train),"training years mismatch")
        check(identical(cs$test,seq.int(r$eval_start,r$eval_end)) && r$n_eval==length(cs$test) && r$visible_end==cs$last,"test years or visible end mismatch")
        donors <- strsplit(r$donors,"|",fixed=TRUE)[[1]]
        members <- pools[donor_pool_id==r$donor_pool_id & included==TRUE,state]
        check(identical(donors,cs$aux) && setequal(members,cs$aux) && r$n_donors==length(cs$aux),"donor identities mismatch")
        check(all(d$run_id==r$run_id & d$spec_id==r$spec_id & d$target==r$target &
                  d$donor_pool_id==r$donor_pool_id & d$data_hash==r$data_hash),"prediction metadata mismatch")
      }
      check(identical(d$year,as.integer(req)) && !anyDuplicated(d$year),"missing or duplicate annual prediction")
      expected <- A$panel[state==cs$target & year %in% req][order(year),cigsale]
      check(length(expected)==nrow(d) && all(abs(d$y_observed-expected)<1e-10),"observed labels mismatch")
      check(all(is.finite(d$y0_hat)) && all(abs(d$y_observed-d$y0_hat-d$gap)<1e-9),"nonfinite prediction or gap identity mismatch")
      if(cs$task=="policy") {
        e <- effects[case_id==cs$id & method==m]; tab <- t3[Method==m]
        check(nrow(e)==1L && nrow(tab)==1L && e$status=="success" &&
          abs(e$mean_gap-mean(d[year %in% cs$test,gap]))<1e-9 && abs(e$gap_2000-d[year==2000,gap])<1e-9 &&
          abs(tab[["Mean gap"]]-e$mean_gap)<=0.0051 && abs(tab[["2000 gap"]]-e$gap_2000)<=0.0051,
          "frozen effect summary/T3 mismatch")
      } else {
        e <- metrics[case_id==cs$id & method==m]
        check(nrow(e)==1L && e$status=="success" && e$n_test==length(req) &&
          abs(sqrt(mean(d$gap^2))-e$RMSE)<1e-9 && abs(mean(abs(d$gap))-e$MAE)<1e-9,"frozen case metrics mismatch")
      }
      passed <- !length(reasons); key <- paste(cs$id,m)
      audit[[key]] <- data.table(case_id=cs$id,task=cs$task,target=cs$target,method=m,baseline_run=cfg$baseline_run,
        source=if(cs$task=="policy")"annual_estimates" else "validation_predictions",train_years=pack(cs$train),
        test_years=pack(cs$test),visible_end=cs$last,donors=pack(cs$aux),n_donors=length(cs$aux),
        spec_id=if(nrow(r))r$spec_id[1] else NA_character_,pool_id=if(nrow(r))r$donor_pool_id[1] else NA_character_,
        fit_id=paste(unique(d$fit_id),collapse="|"),planned_years=length(req),found_years=nrow(d),
        status=if(passed)"matched" else "excluded",reason=pack(reasons))
      if(passed) ans[[key]] <- d[,.(case_id=cs$id,task=cs$task,variant=cs$variant,target=cs$target,method=m,year,
                observed=y_observed,prediction=y0_hat,error=gap,role=ifelse(year %in% cs$test,"evaluation","training"),
                ok=TRUE,origin=if(m=="SCM_ADH")"frozen historical reference" else "frozen outcome baseline")]
    }
  }
  list(pred=bind(ans),audit=bind(audit),t4=t4)
}
coverage <- function(cases,p,methods,baseaudit) {
  out <- list()
  for(cs in cases) {
    e <- CJ(method=methods,year=cs$test)
    x <- p[case_id==cs$id]
    ok <- x[,.(ok=.N==1L && all(ok & is.finite(prediction) & is.finite(observed))),by=.(method,year)]
    e <- merge(e,ok,by=c("method","year"),all.x=TRUE)
    set(e,which(is.na(e$ok)),"ok",FALSE)
    fails <- e[ok==FALSE,.(years=pack(year)),by=method]
    notes <- if(nrow(fails)) paste(fails$method,fails$years,sep=":",collapse=" / ") else ""
    if(nrow(baseaudit)) {
      mismatches <- baseaudit[case_id==cs$id & status=="excluded",reason]
      if(length(mismatches)) notes <- paste(notes,pack(mismatches))
    }
    out[[cs$id]] <- e[,.(planned_cells=.N,successful_cells=sum(ok)),by=method][,
       `:=`(case_id=cs$id,task=cs$task,target=cs$target,common=all(e$ok),reason=notes)]
  }
  bind(out)
}
error_metrics <- function(observed,prediction) {
  err <- observed-prediction
  list(n=length(err),rmse=sqrt(mean(err^2)),mae=mean(abs(err)),mean_error=mean(err),sse=sum(err^2))
}
produce_outputs <- function(A,cases,cps,cfg,baseline,out) {
  run <- jsonlite::read_json(file.path(out,"run_manifest.json"))$run_id
  write <- function(x,name) {
    tab <- copy(x)
    tab[,run_id:=run]
    fwrite(tab,file.path(out,paste0(name,".csv")),na="NA")
  }
  tagged <- function(field) bind(lapply(cps,function(obj) {
    s <- obj$result$case; d <- obj$result[[field]]
    if(is.null(d)||!nrow(d)) return(NULL)
    copy(d)[,`:=`(case_id=s$id,task=s$task,target=s$target,variant=s$variant)]
  }))
  states <- A$states
  runs <- bind(lapply(cps,function(obj)data.table(case_id=obj$result$case$id,task=obj$result$case$task,
    target=obj$result$case$target,status=obj$status,reason=obj$reason,started_utc=obj$started_utc,
    finished_utc=obj$finished_utc,elapsed_seconds=obj$seconds,checkpoint=file.path("checkpoints",paste0(obj$result$case$id,".rds")))))
  write(runs,"case_status")
  for(pair in list(c("grid","cv_grid"),c("pooled","cv_pooled_candidates"),c("inner_cells","cv_cell_predictions"),
                   c("selected","selected_configurations"),c("diagnostics","fit_diagnostics"),
                   c("masks","fold_masks"),c("weights","source_weights"),c("sensitivity","tolerance_sensitivity"))) {
    d <- tagged(pair[1])
    if(pair[1]=="grid") d[,`:=`(target_only_eligible=branch=="NO_TRANSFER",size_tl_eligible=branch=="SAMPLE_SIZE",
                                cv_tl_eligible=TRUE)]
    write(d,pair[2])
  }
  masks <- tagged("masks"); w <- tagged("weights")
  inner_weights <- w[source=="main",.(fold,case_id,branch,eta,n_main=source_n,alpha_main=weight)]
  n_aux <- masks[role=="auxiliary_train",.(n_aux_pool=sum(n)),by=.(case_id,fold)]
  sw <- merge(tagged("selected")[status=="selected",.(method,branch,id,case_id,task,target)],inner_weights,
              by=c("case_id","branch"),allow.cartesian=TRUE)
  sw <- merge(sw,n_aux,by=c("case_id","fold"))
  sw[,n_aux_used:=ifelse(branch=="NO_TRANSFER",0L,n_aux_pool)]
  write(sw,"selected_weights_by_fold")
  imported <- import_baselines(A,cases,baseline,cfg)
  write(imported$audit,"baseline_match_audit")
  newp <- tagged("pred"); newp[,origin:="extension"]
  all <- bind(list(newp,imported$pred))
  effect <- function(x) x[,.(pre_n=sum(role=="training"),pre_rmspe=sqrt(mean((observed[role=="training"]-prediction[role=="training"])^2)),
      post_n=sum(role=="evaluation"),mean_gap=mean(observed[role=="evaluation"]-prediction[role=="evaluation"]),gap_2000=(observed[year==2000]-prediction[year==2000])[1],
      reference_year=2000,post_observed_mean=mean(observed[role=="evaluation"]),post_counterfactual_mean=mean(prediction[role=="evaluation"]),
      eta=eta[1],config_id=id[1],status=if(all(ok))"success" else "failed"),by=.(case_id,task,variant,method,origin)]
  main <- all[task=="policy"]; main[,gap:=observed-prediction]; main[,error:=NULL]; main[,role:=ifelse(role=="training","pre_policy_training","post_policy_effect")]
  setnames(main,"prediction","counterfactual"); write(main[order(method,year)],"policy_annual_estimates")
  write(effect(all[task=="policy"]),"policy_effect_summary")
  robust <- all[task %in% c("policy","robustness") & origin=="extension"]; robust[,gap:=observed-prediction]; robust[,error:=NULL]; robust[,role:=ifelse(role=="training","pre_policy_training","post_policy_effect")]
  setnames(robust,"prediction","counterfactual")
  write(robust[order(case_id,method,year)],"policy_robustness_annual")
  write(effect(all[task %in% c("policy","robustness") & origin=="extension"]),"policy_robustness_summary")
  val_cases <- Filter(function(s)s$task %in% c("ca_validation","donor_validation"),cases)
  methods <- c(method_ids,"SCM_OUTCOME","DID")
  val <- all[task %in% c("ca_validation","donor_validation") & role=="evaluation"]
  cov <- coverage(val_cases,val,methods,imported$audit)
  write(cov,"policy_evaluation_coverage")
  val <- merge(val,unique(cov[,.(case_id,common,exclusion=reason)]),by="case_id")
  val[,horizon:=year-min(year)+1L,by=case_id]
  write(val[order(task,case_id,year,method)],"policy_validation_predictions")
  v <- val[common==TRUE]
  cm <- v[,error_metrics(observed,prediction),by=.(task,case_id,target,method)]
  write(cm,"policy_validation_case_metrics")
  agg <- v[,error_metrics(observed,prediction),by=.(task,method)]
  agg <- merge(agg,cm[,.(mean_case_rmse=mean(rmse),median_case_rmse=median(rmse)),by=.(task,method)],by=c("task","method"))
  counts <- cov[,.(planned_cases=.N,common_cases=sum(common),planned_cells=sum(planned_cells),available_cells=sum(successful_cells)),by=.(task,method)]
  agg <- merge(counts,agg,by=c("task","method"),all.x=TRUE)
  setnames(agg,"rmse","pooled_rmse"); write(agg,"policy_validation_metrics")
  t4 <- imported$t4
  freeze <- agg[method %in% c("SCM_OUTCOME","DID"),.(Sample=ifelse(task=="ca_validation","CA blocks","38 donors"),
      Method=method,mean_case_rmse,median_case_rmse,pooled_rmse,full=planned_cases==common_cases)]
  freeze <- merge(freeze,t4,by=c("Sample","Method"))
  freeze[,max_abs_rounding_difference:=pmax(abs(mean_case_rmse-Macro),abs(median_case_rmse-Median),abs(pooled_rmse-Pooled))]
  write(freeze,"baseline_T4_crosscheck")
  stopifnot(all(freeze[full==TRUE,max_abs_rounding_difference]<=0.0051))
  pv <- v[task=="donor_validation"]; pc <- cm[task=="donor_validation"]
  pv[,horizon_block:=c("1-4","5-8","9-12")[(horizon-1L)%/%4L+1L]]
  center_by_case <- unique(pv[method=="Target_NNM",.(case_id,training_mean=center)])
  pv <- merge(pv,center_by_case,by="case_id")
  hz <- pv[,c(error_metrics(observed,prediction),list(mean_prediction_minus_pre_mean=mean(prediction-training_mean),
        mean_abs_prediction_minus_pre_mean=mean(abs(prediction-training_mean)),
        mean_observed_minus_pre_mean=mean(observed-training_mean),mean_abs_observed_minus_pre_mean=mean(abs(observed-training_mean)))),
        by=.(method,horizon_block)]
  write(hz,"policy_validation_horizon")
  write(pv[,error_metrics(observed,prediction),by=.(year,horizon,method)],"pseudo_year_metrics")
  pair <- merge(pc[,.(target,method_a=method,rmse_a=rmse,sse_a=sse)],pc[,.(target,method_b=method,rmse_b=rmse,sse_b=sse)],
                by="target",allow.cartesian=TRUE)[match(method_a,methods)<match(method_b,methods)]
  pair[, `:=`(delta_rmse=rmse_a-rmse_b,sse_gain_b=sse_a-sse_b)]
  pair[,winner:=ifelse(abs(delta_rmse)<=cfg$pair_tie_rmse,"tie",ifelse(delta_rmse<0,method_a,method_b))]
  write(pair,"pseudo_state_paired_rmse")
  write(pair[,.(states=.N,mean_delta_a_minus_b=mean(delta_rmse),median_delta_a_minus_b=median(delta_rmse),
    wins_a=sum(winner==method_a),wins_b=sum(winner==method_b),ties=sum(winner=="tie")),by=.(method_a,method_b)],"pseudo_paired_summary")
  both <- dcast(pv[method %in% c("Size_TL","CV_TL")],target+year+horizon+horizon_block~method,value.var="error")
  both[,sse_gain_cv:=Size_TL^2-CV_TL^2]
  write(both,"adaptive_paired_cell_errors")
  write(both[,.(n=.N,sse_gain_cv=sum(sse_gain_cv)),by=.(year,horizon,horizon_block)],"adaptive_gain_by_year")
  write(both[,.(n=.N,sse_gain_cv=sum(sse_gain_cv)),by=target][order(-sse_gain_cv)],"adaptive_gain_by_state")
  b <- v[origin=="extension"]; b[,s1_error:=observed-stage1]
  stage <- function(d,by) d[,.(n=.N,stage1_rmse=sqrt(mean(s1_error^2)),corrected_rmse=sqrt(mean(error^2)),
    rmse_change=sqrt(mean(error^2))-sqrt(mean(s1_error^2)),stage1_mae=mean(abs(s1_error)),corrected_mae=mean(abs(error))),by=by]
  write(stage(b,c("task","case_id","target","method")),"two_stage_policy_case_metrics")
  write(stage(b,c("task","method")),"two_stage_policy_summary")
  tc <- Filter(function(s)s$task=="treated",cases); tp <- newp[task=="treated" & role=="evaluation"]
  tcv <- coverage(tc,tp,method_ids,data.table())
  write(tcv,"treated_evaluation_coverage")
  tp <- merge(tp,unique(tcv[,.(case_id,common,exclusion=reason)]),by="case_id")
  write(tp[order(year,method)],"treated_observed_holdout_predictions")
  t <- tp[common==TRUE]; t[,s1_error:=observed-stage1]
  tm <- t[,error_metrics(observed,prediction),by=.(case_id,method)]; tm[,scope:="block"]
  pooled <- t[,error_metrics(observed,prediction),by=method]; pooled[, `:=`(case_id="all_blocks",scope="pooled")]
  write(bind(list(tm,pooled)),"treated_observed_holdout_metrics")
  write(stage(t,c("case_id","method")),"treated_two_stage_case_metrics")
  write(stage(t,"method"),"treated_two_stage_summary")
}
