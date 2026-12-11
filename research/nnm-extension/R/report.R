method_names <- c(Target_NNM="Target-only NNM",Size_TL="Size-based TL",CV_TL="CV-weighted TL",
                  SCM_ADH="SCM (ADH)",SCM_OUTCOME="Outcome SCM",DID="DiD",Observed="Observed")
fmt <- function(x,k=2L) {
  x[is.finite(x) & abs(x)<0.5*10^(-k)] <- 0
  ifelse(is.finite(x),formatC(x,format="f",digits=k),"--")
}
make_figures <- function(o,d) {
  library(ggplot2)
  annual <- fread(file.path(o,"policy_annual_estimates.csv"))
  pair <- fread(file.path(o,"pseudo_state_paired_rmse.csv"))[method_a=="Size_TL" & method_b=="CV_TL"]
  factor_panel <- function(x)factor(x,levels=c("Matrix completion","Frozen SCM and DiD"))
  chart <- copy(annual)
  chart[,panel:=factor_panel(ifelse(method %in% method_ids,"Matrix completion","Frozen SCM and DiD"))]
  obs <- unique(annual[,.(year,observed)])
  obs <- bind(lapply(levels(chart$panel),function(z) copy(obs)[,panel:=factor_panel(z)]))
  obs[,method:="Observed"];obs[,counterfactual:=observed]
  order_lines <- c("Observed",method_ids,"SCM_OUTCOME","DID","SCM_ADH")
  colors <- c(Observed="#171D24",Target_NNM="#B45220",Size_TL="#174C85",CV_TL="#008370",
              SCM_ADH="#747474",SCM_OUTCOME="#654D95",DID="#A04455")
  styles <- c(Observed="solid",Target_NNM="longdash",Size_TL="solid",CV_TL="dotted",
              SCM_ADH="dotdash",SCM_OUTCOME="solid",DID="dashed")
  labels <- method_names; labels["CV_TL"] <- "CV-weighted TL (circles)"
  them <- theme_minimal(base_size=12,base_family="sans")+
    theme(panel.grid.minor=element_blank(),panel.grid.major.x=element_blank(),panel.grid.major.y=element_line(colour="#DEE3E8"),
          strip.text=element_text(face="bold",colour="#1A3447",hjust=0),plot.title=element_text(face="bold",size=15),
          plot.subtitle=element_text(size=10,colour="#3E4B55",margin=margin(b=9)),
          legend.position="bottom",legend.title=element_blank(),legend.text=element_text(size=9),
          legend.key.width=grid::unit(0.38,"in"),panel.spacing=grid::unit(0.24,"in"),
          plot.margin=margin(8,14,6,8),axis.title=element_text(size=10),axis.text=element_text(colour="#28343D"))
  chart_for <- function(gap=FALSE) {
    dat <- if(gap) copy(chart) else bind(list(chart,obs))
    # Set the plotted column explicitly, so the boolean flag cannot shadow the gap column.
    dat$value <- if(gap) dat[["gap"]] else dat[["counterfactual"]]
    dat[,method:=factor(method,levels=order_lines)]
    methods <- intersect(order_lines,as.character(unique(dat$method)))
    p <- ggplot(dat,aes(year,value))+
      annotate("rect",xmin=1989,xmax=2000.3,ymin=-Inf,ymax=Inf,fill="#EBF3F5")+
      geom_vline(xintercept=1989,linewidth=0.42,colour="#597780",linetype="dashed")
    if(gap) p <- p+geom_hline(yintercept=0,linewidth=0.34,colour="#6F7982")
    p+geom_line(aes(colour=method,linetype=method),linewidth=0.80)+
      geom_point(data=dat[method=="CV_TL" & year%%2L==0L],aes(colour=method),shape=1,size=2,stroke=.75,show.legend=FALSE)+
      facet_wrap(~panel,nrow=1)+
      scale_color_manual(values=colors,breaks=methods,labels=unname(labels[methods]),name=NULL)+
      scale_linetype_manual(values=styles,breaks=methods,labels=unname(labels[methods]),name=NULL)+
      scale_x_continuous(breaks=c(1970,1980,1989,2000),limits=c(1969.7,2000.3),expand=expansion(mult=0.02))+
      labs(title=if(gap)"California sales gaps" else "California cigarette sales",
           subtitle="Target training 1970–1988   |   Shading starts with Proposition 99 in 1989",
           x="Year",y=if(gap)"Observed minus counterfactual (packs/person/year)" else "Packs per person per year")+
      them+guides(colour=guide_legend(nrow=2,byrow=TRUE),linetype=guide_legend(nrow=2,byrow=TRUE))
  }
  save_plot <- function(p,base,w,h) {
    vector_pdf <- function(filename,width,height,...) grDevices::pdf(filename,width=width,height=height,
      encoding="WinAnsi.enc",useDingbats=FALSE,...)
    ggplot2::ggsave(file.path(d,paste0(base,".pdf")),plot=p,width=w,height=h,device=vector_pdf,bg="white")
    ggplot2::ggsave(file.path(d,paste0(base,".png")),plot=p,width=w,height=h,dpi=300,bg="white")
  }
  save_plot(chart_for(FALSE),"paths",9.2,4.25)
  save_plot(chart_for(TRUE),"gaps",9.2,4.25)
  pair <- pair[order(target)]
  split_at <- ceiling(nrow(pair)/2)
  blocks <- split(pair$target,ceiling(seq_len(nrow(pair))/split_at))
  strip <- vapply(blocks,function(x)paste(x[1],tail(x,1),sep=" – "),"")
  pair[,panel:=factor(rep(strip,lengths(blocks)),levels=strip)]
  pair[,state:=factor(target,levels=rev(target))]
  pair[,delta:=-delta_rmse]
  pair[,direction:=factor(ifelse(winner=="CV_TL","Lower with CV",ifelse(winner=="tie","Tie","Higher with CV")),
                          levels=c("Lower with CV","Tie","Higher with CV"))]
  p <- ggplot(pair,aes(y=state))+
    geom_vline(xintercept=0,colour="#4D5E6A",linewidth=.45)+
    geom_segment(aes(x=0,xend=delta,yend=state,colour=direction),linewidth=.85,show.legend=FALSE)+
    geom_point(aes(x=delta,colour=direction,shape=direction),size=2.4)+
    scale_color_manual(values=c("Lower with CV"="#00796C","Tie"="#707D86","Higher with CV"="#B24E24"))+
    scale_shape_manual(values=c("Lower with CV"=16,"Tie"=1,"Higher with CV"=17))+
    facet_wrap(~panel,nrow=1,scales="free_y")+
    labs(title="Change in held-out RMSE under adaptive weighting",
      subtitle="38 pseudo-treated states   |   Target training 1970–1988   |   Holdout 1989–2000",
      x="CV-weighted minus size-based RMSE (packs per person per year)",y=NULL)+
    them+theme(panel.grid.major.y=element_line(colour="#EDF0F2"),axis.text.y=element_text(size=9),
               legend.position="bottom",strip.text=element_text(face="bold",hjust=0))
  save_plot(p,"paired",9.2,6.05)
}
tex_table <- function(dir,name,caption,label,headers,rows,align=NULL,note=NULL) {
  if(is.null(align)) align <- paste0("l",strrep("r",ncol(rows)-1L))
  lines <- c("\\begin{table}[!htbp]","\\centering","\\small",paste0("\\caption{",caption,"}"),
    paste0("\\label{tab:nnm-",label,"}"),paste0("\\begin{tabular}{@{}",align,"@{}}"),"\\toprule",
    paste0(paste(headers,collapse=" & ")," \\\\"),"\\midrule",
    apply(as.matrix(rows),1,function(x)paste0(paste(trimws(x),collapse=" & ")," \\\\")),"\\bottomrule","\\end{tabular}")
  if(name=="robustness") {
    at <- match("\\toprule",lines)
    lines <- append(lines,c("\\multicolumn{1}{c}{} & \\multicolumn{3}{c}{Mean gap, 1989--2000} & \\multicolumn{3}{c}{2000 gap} \\\\",
                            "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}"),after=at)
  }
  if(length(note)) lines <- c(lines,"\\par\\smallskip",paste0("\\begin{minipage}{0.96\\linewidth}\\footnotesize ",note,"\\end{minipage}"))
  writeLines(c(lines,"\\end{table}"),file.path(dir,paste0(name,".tex")))
}
render_report <- function(out,cfg) {
  rd <- function(n)fread(file.path(out,paste0(n,".csv")))
  report <- file.path(out,"report");td <- file.path(report,"tables"); fd <- file.path(report,"figures")
  dir.create(td,recursive=TRUE,showWarnings=FALSE);dir.create(fd,showWarnings=FALSE)
  m <- method_ids; all_methods <- c(m,"SCM_OUTCOME","DID","SCM_ADH")
  policy <- rd("policy_effect_summary")[order(match(method,all_methods))]
  annual <- rd("policy_annual_estimates"); metrics <- rd("policy_validation_metrics")
  cases <- rd("case_status"); coverage <- rd("policy_evaluation_coverage")
  stage <- rd("two_stage_policy_summary"); stages <- rd("two_stage_policy_case_metrics")
  ts <- rd("treated_observed_holdout_metrics"); st <- rd("treated_two_stage_summary")
  rob <- rd("policy_robustness_summary"); paired <- rd("pseudo_paired_summary"); pairs <- rd("pseudo_state_paired_rmse")
  hz <- rd("policy_validation_horizon"); weights <- rd("selected_weights_by_fold")
  gain <- rd("adaptive_gain_by_state")[order(-sse_gain_cv)]; gy <- rd("adaptive_gain_by_year")
  selected <- rd("selected_configurations"); drop <- rd("prespecified_donor_deletion")
  diag <- rd("fit_diagnostics"); sens <- rd("tolerance_sensitivity"); reg <- rd("case_registry")
  audited <- rd("acceptance_checks")
  mismatch <- rd("baseline_match_audit")[status!="matched"]
  if(any(cases$status!="success") || any(!coverage$common) || nrow(mismatch) ||
     any(!audited$status %in% c("pass","optional_unavailable"))) {
    template_dir <- file.path(ext,"templates")
    for(file in c("methods.tex","limitations.tex","extension.tex","standalone.tex"))
      file.copy(file.path(template_dir,file),file.path(report,file),overwrite=TRUE)
    writeLines(c("\\section{Results from completed cases}",
      sprintf("%d of %d planned cases completed. The case registry and solver diagnostics retain every failure and its reason.",
              sum(cases$status=="success"),nrow(cases)),
      "Tables of machine-readable predictions and common-case scores accompany this partial run."),
      file.path(report,"results.tex"))
    writeLines(c("\\section{Audit status}",
      sprintf("%d baseline specifications passed the matching audit. The acceptance table identifies unresolved checks.",
              rd("baseline_match_audit")[status=="matched",.N])),file.path(report,"diagnostics.tex"))
    finish_report(report)
    return(invisible(FALSE))
  }
  make_figures(out,fd)
  label <- function(x)unname(method_names[x])
  paths <- function(name,caption) {
    writeLines(c("\\begin{figure}[!htbp]","\\centering",
      paste0("\\includegraphics[width=0.98\\linewidth]{\\NNMpath/figures/",name,".pdf}"),
      paste0("\\caption{",caption,"}"),paste0("\\label{fig:nnm-",name,"}"),"\\end{figure}"),
      file.path(fd,paste0(name,".tex")))
  }
  paths("paths","Observed and counterfactual California sales. The dashed vertical line marks the first policy year. Circles mark the CV-weighted fit on top of the size-based fit where the estimates coincide.")
  paths("gaps","Annual observed-minus-fitted gaps. Pre-1989 values are training discrepancies. Shaded years show estimated policy gaps under each counterfactual model.")
  paths("paired","Each point compares the same state's twelve observed holdout years. Negative differences favor CV weighting. The tie tolerance is $10^{-6}$ packs per person per year.")
  tbl <- function(name,caption,headers,rows,align=NULL,note=NULL)tex_table(td,name,caption,name,headers,rows,align,note)
  tbl("policy","California sales and estimated policy gaps, in packs per person per year.",
    c("Estimator","Pre RMSPE","Post mean $\\widehat Y(0)$","Mean gap","2000 gap"),
    policy[,.(label(method),fmt(pre_rmspe),fmt(post_counterfactual_mean),fmt(mean_gap),fmt(gap_2000))],
    note="Pre-policy training covers 1970--1988. Post-policy averages cover 1989--2000. SCM (ADH) is the historical original-predictor specification.")
  met <- metrics[order(match(task,c("ca_validation","donor_validation")),match(method,all_methods))]
  tbl("validation","Independent validation against observed untreated sales.",
    c("Holdout","Estimator","Cases","Mean","Median","Pooled","MAE","Bias"),
    met[,.(ifelse(task=="ca_validation","CA blocks","Donor states"),label(method),paste0(common_cases,"/",planned_cases),
           fmt(mean_case_rmse),fmt(median_case_rmse),fmt(pooled_rmse),fmt(mae),fmt(mean_error))],"llrrrrrr",
    "Mean and median summarize case RMSE. Pooled RMSE, MAE and bias weight each held-out state-year equally. Bias is observed minus predicted, in packs per person per year.")
  tt <- dcast(ts[scope=="block"],method~case_id,value.var="rmse")
  tt <- merge(tt,ts[scope=="pooled",.(method,rmse,mae)],by="method")[order(match(method,m))]
  tbl("treated","Block reconstruction of observed California treated sales.",c("Estimator","1989--92","1993--96","1997--00","Pooled RMSE","Pooled MAE"),
    tt[,.(label(method),fmt(treated_1989),fmt(treated_1993),fmt(treated_1997),fmt(rmse),fmt(mae))],
    note="The first three numeric columns are RMSEs for four-cell treated holdouts. Each outer fit observes the other eight treated cells. Units are packs per person per year.")
  br <- unlist(cfg$branches)
  wc <- weights[method=="CV_TL" & fold=="outer" & task=="donor_validation",.N,by=branch][match(br,branch)]
  wc[is.na(N),N:=0L]
  ss_eta <- weights[task=="donor_validation" & method=="Size_TL" & fold=="outer",unique(eta)]
  tbl("weights","Auxiliary shares selected for the 38 pseudo-treated states.",
    c("Adaptive branch","States"),data.frame(branch=c("Target-only",br[2:6],paste0("Sample size ($\\eta=",fmt(ss_eta,5),"$)")),N=wc$N),
    note="Each pseudo-target uses 19 target observations and 1,147 donor observations in the final refit. Inner-fold sample-size shares are recomputed on their own masks.")
  by_state <- stages[task=="donor_validation",.(lower=sum(rmse_change < -cfg$pair_tie_rmse),higher=sum(rmse_change>cfg$pair_tie_rmse),
                tie=sum(abs(rmse_change)<=cfg$pair_tie_rmse)),by=method]
  stage <- merge(stage,by_state,by="method")
  ss <- stage[method %in% m[2:3]][order(task,match(method,m))]
  srows <- ss[,.(sample=ifelse(task=="ca_validation","CA pre-policy","Donor states"),method=label(method),
    before=fmt(stage1_rmse),after=fmt(corrected_rmse),counts=ifelse(task=="donor_validation",paste(lower,higher,tie,sep=" / "),"--"))]
  tbl("stages","Contribution of the target correction on held-out observations.",c("Task","Estimator","Stage 1","Stages 1+2","Lower / higher / tied"),
    srows,"llrrr", "RMSE is in packs per person per year. Counts compare corrected and first-stage RMSE within each pseudo-state.")
  hh <- dcast(hz,method~horizon_block,value.var="rmse")[order(match(method,all_methods))]
  tbl("horizons","Pseudo-state pooled RMSE by years since the pseudo-intervention.",c("Estimator","Years 1--4","Years 5--8","Years 9--12"),
      hh[,.(label(method),fmt(get("1-4")),fmt(get("5-8")),fmt(get("9-12")))],
      note="Each cell summarizes 152 held-out state-years from the same 38 states. Units are packs per person per year.")
  focus <- paired[method_a %in% m & method_b %in% c("Size_TL","CV_TL","SCM_OUTCOME","DID")]
  tbl("paired","Paired pseudo-state comparisons using RMSE.",c("Estimator A","Estimator B","Mean A minus B","A wins","B wins","Ties"),
      focus[,.(label(method_a),label(method_b),fmt(mean_delta_a_minus_b),wins_a,wins_b,ties)],"llrrrr",
      "A win means lower twelve-year RMSE for the named estimator. The first two rows compare transfer with its target-only counterpart.")
  ro <- dcast(rob,case_id~method,value.var=c("mean_gap","gap_2000"))
  ro <- ro[match(c("CA_main","CA_short","CA_small_L","CA_drop_donor"),case_id)]
  tbl("robustness","California sensitivity to history, Hankel dimension, and donor removal.",
      c("Specification","Target","Size TL","CV TL","Target","Size TL","CV TL"),
      ro[,.(c("Full history","1975 start","Smaller $L$",paste("Drop",drop$donor)),fmt(mean_gap_Target_NNM),fmt(mean_gap_Size_TL),
            fmt(mean_gap_CV_TL),fmt(gap_2000_Target_NNM),fmt(gap_2000_Size_TL),fmt(gap_2000_CV_TL))],
      note="All values are observed minus counterfactual, in packs per person per year. Every row retunes all three estimators.")
  # Numerical prose is generated from final CSVs. Save the unrounded source value beside every substitution.
  values <- list()
  put <- function(key,x,src,k=2L) {
    stopifnot(length(x)==1L,!is.na(x))
    rendered <- if(is.numeric(x))fmt(x,k) else as.character(x)
    values[[key]] <<- data.table(token=key,raw=as.character(x),rendered=rendered,source=src)
  }
  eff <- function(key,model,col)put(key,policy[method==model][[col]],"policy_effect_summary.csv")
  eff("obs","CV_TL","post_observed_mean");eff("cf","CV_TL","post_counterfactual_mean");eff("att","CV_TL","mean_gap")
  eff("tl_end","CV_TL","gap_2000");eff("did","DID","mean_gap");eff("did_end","DID","gap_2000")
  eff("scm","SCM_OUTCOME","mean_gap");eff("adh","SCM_ADH","mean_gap");eff("target_att","Target_NNM","mean_gap")
  eff("target_pre","Target_NNM","pre_rmspe")
  ans <- selected[case_id=="CA_main" & method=="CV_TL"]
  put("eta",100*policy[method=="CV_TL",eta],"policy_effect_summary.csv")
  put("r1",ans$r1,"selected_configurations.csv");put("r2",ans$r2,"selected_configurations.csv")
  last <- annual[year==2000 & method=="Target_NNM"]
  put("center",last$center,"policy_annual_estimates.csv");put("target_end",last$counterfactual,"policy_annual_estimates.csv")
  for(task_name in c("ca_validation","donor_validation")) for(i in seq_along(all_methods[2:5])) {
    model <- all_methods[i+1L]; key <- paste0(if(task_name=="ca_validation")"ca_" else "ps_",c("size","cv","scm","did")[i])
    put(key,metrics[task==task_name & method==model,pooled_rmse],"policy_validation_metrics.csv")
  }
  pv <- metrics[task=="donor_validation" & method=="CV_TL"]
  put("bias_cv",pv$mean_error,"policy_validation_metrics.csv");put("cells",pv$n,"policy_validation_metrics.csv",0)
  pairval <- function(key,a,b,col)put(key,paired[method_a==a & method_b==b][[col]],"pseudo_paired_summary.csv",0)
  pairval("cv_wins",m[2],m[3],"wins_b");pairval("cv_losses",m[2],m[3],"wins_a");pairval("cv_ties",m[2],m[3],"ties")
  pairval("fx_good",m[1],m[2],"wins_b");pairval("fx_bad",m[1],m[2],"wins_a")
  pairval("ad_good",m[1],m[3],"wins_b");pairval("ad_bad",m[1],m[3],"wins_a")
  enumerate <- function(x) {if(length(x)<2)return(paste(x,collapse=""));paste(paste(head(x,-1),collapse=", "),tail(x,1),sep=" and ")}
  put("harm_states",enumerate(pairs[method_a==m[1] & method_b==m[3] & winner==m[1],target]),"pseudo_state_paired_rmse.csv")
  put("topstates",enumerate(head(gain$target,3)),"adaptive_gain_by_state.csv")
  put("topshare",100*sum(head(gain$sse_gain_cv,3))/sum(gain[sse_gain_cv>0,sse_gain_cv]),"adaptive_gain_by_state.csv",1)
  put("without_top",-sum(tail(gain$sse_gain_cv,-3)),"adaptive_gain_by_state.csv",0)
  put("lateshare",100*sum(gy[horizon>=9,sse_gain_cv])/sum(gy$sse_gain_cv),"adaptive_gain_by_year.csv",1)
  hor <- function(key,model,block,col,mult=1)put(key,mult*hz[method==model & horizon_block==block][[col]],"policy_validation_horizon.csv")
  hor("t_h1",m[1],"1-4","rmse");hor("t_h3",m[1],"9-12","rmse");hor("cv_h1",m[3],"1-4","rmse");hor("cv_h3",m[3],"9-12","rmse")
  hor("t_late_center",m[1],"9-12","mean_prediction_minus_pre_mean");hor("obs_late_center",m[1],"9-12","mean_observed_minus_pre_mean",-1)
  for(i in 2:3)put(paste0("s1_",c("","size","cv")[i]),stage[method==m[i] & task=="donor_validation",stage1_rmse],"two_stage_policy_summary.csv")
  for(i in 1:3) {
    key <- c("target","size","cv")[i];pp <- ts[scope=="pooled" & method==m[i]]
    put(paste0("tr_",key),pp$rmse,"treated_observed_holdout_metrics.csv")
    if(i>1) put(paste0("ma_",key),pp$mae,"treated_observed_holdout_metrics.csv")
  }
  for(i in 1:3)put(c("short","small","drop")[i],rob[method=="CV_TL" & case_id==c("CA_short","CA_small_L","CA_drop_donor")[i],mean_gap],"policy_robustness_summary.csv")
  put("smallL",reg[case_id=="CA_small_L",hankel_rows],"case_registry.csv",0)
  put("dropped",drop$donor,"prespecified_donor_deletion.csv");put("donorwt",drop$weight,"prespecified_donor_deletion.csv",3)
  put("tight_delta",max(sens$max_abs_prediction_change),"tolerance_sensitivity.csv",3)
  put("retry",diag[status=="retry",.N],"fit_diagnostics.csv",0);put("cases",cases[status=="success",.N],"case_status.csv",0)
  vt <- bind(values)
  fwrite(vt,file.path(report,"report_values.csv"))
  template_dir <- file.path(ext,"templates")
  for(name in list.files(template_dir,pattern="\\.tex$")) {
    txt <- readLines(file.path(template_dir,name))
    for(j in seq_len(nrow(vt))) txt <- gsub(paste0("@@",vt$token[j],"@@"),vt$rendered[j],txt,fixed=TRUE)
    stopifnot(!any(grepl("@@",txt,fixed=TRUE)));writeLines(txt,file.path(report,name))
  }
  finish_report(report)
}

finish_report <- function(report) {
  p <- unname(Sys.which("pdflatex"))
  local_tex <- "/appl/texlive-20220516/2022/bin/x86_64-linux/pdflatex"
  if(!nzchar(p) && file.exists(local_tex))p <- local_tex
  jsonlite::write_json(list(ggplot2=as.character(packageVersion("ggplot2")),graphics="R vector PDF (WinAnsi) and 300 dpi PNG",
      tex=if(nzchar(p)) system2(p,"--version",stdout=TRUE)[1] else "unavailable",
      compiled=nzchar(p)),file.path(report,"build_info.json"),auto_unbox=TRUE,pretty=TRUE)
  if(nzchar(p)) {
    wd <- getwd();on.exit(setwd(wd),add=TRUE);setwd(report)
    for(i in 1:2) {
      file <- paste0("latex_pass",i,".log")
      status <- system2(p,c("-interaction=nonstopmode","-halt-on-error","-file-line-error","standalone.tex"),stdout=file,stderr=file)
      if(status!=0L)stop("LaTeX compilation failed; inspect ",file.path(report,file))
    }
    ll <- readLines("standalone.log")
    stopifnot(file.exists("standalone.pdf"),!any(grepl("undefined references|Reference .* undefined",ll)))
  }
  invisible(TRUE)
}
