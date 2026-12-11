run_checks <- function(A,cases,cps,cfg,ext,out) {
  checks <- list()
  add <- function(name,value,tol,detail,status=NULL) {
    if(is.null(status)) status <- if(is.finite(value) && value<=tol)"pass" else "fail"
    checks[[length(checks)+1L]] <<- data.table(check=name,value=as.numeric(value),tolerance=tol,status=status,detail=detail)
  }
  deviation <- function(x,y) {if(!length(x)||length(x)!=length(y)||any(!is.finite(c(x,y))))return(Inf);max(abs(x-y))}
  std <- function(s,g,r) safe_solve(s,g,r,TRUE,cfg)
  # Explicit double loops form an adjoint independent of the production lift index.
  v <- c(1,-2,0.5,1.5,-1,0,2)
  g <- list(nr=3,nc=5,p=7,index=as.integer(outer(1:3,1:5,"+")-2L))
  W <- matrix(sin(seq_len(15)),3,5); H <- matrix(v[g$index+1L],3,5)
  sums <- numeric(7)
  for(i in 1:3)for(j in 1:5)sums[i+j-1L] <- sums[i+j-1L]+W[i,j]
  add("Hankel adjoint",abs(sum(W*H)-sum(sums*v)),1e-12,"Inner products from independent summation")
  Hraw <- 100+8*H
  reconstructed <- vapply(seq_along(v),function(t)mean(Hraw[row(Hraw)+col(Hraw)-1L==t]),0.)
  add("Hankel extraction and units",deviation(reconstructed,100+8*v),1e-12,"Every anti-diagonal in original units")
  full <- matrix(c(2,0,1,0,3,-1),3,2); I <- list(nr=3,nc=2,p=6,index=0:5)
  s <- stats_of(1:6,as.vector(full),6); r <- 0.32
  exact <- svd(full); thresh <- r*max(exact$d)
  prox <- exact$u %*% diag(pmax(exact$d-thresh,0)) %*% t(exact$v)
  z <- std(s,I,r)
  add("Fully observed identity closed-form SVT",deviation(z$x,prox),2e-6,"Equal cell weight, independently decomposed raw matrix")
  add("SVT zero certificate",max(abs(std(s,I,1)$x)),1e-12,"All singular values below or at the zero threshold")
  add("SVT diagonal threshold",{
    ex <- std(stats_of(1:4,c(4,0,0,1),4),list(nr=2,nc=2,p=4,index=0:3),0.5)
    deviation(ex$x,c(2,0,0,0))},2e-6,"Soft-thresholds (4,1) by 2")
  zzero <- std(stats_of(1:3,c(0,0,0),7),g,0.08)
  add("Identically zero b",max(abs(zzero$x)),0,"Certified deterministic zero with finite diagnostics")
  sm <- stats_of(c(1,2,4,6),c(1.2,-0.35,0.7,-0.2),7)
  han <- std(sm,g,.08)
  jf <- file.path(out,"independent_hankel.json")
  py <- Sys.which("python3")
  available <- nzchar(py) && system2(py,c("-c",shQuote("import cvxpy, clarabel")),stdout=FALSE,stderr=FALSE)==0
  if(available) {
    log <- file.path(out,"independent_hankel.log")
    ret <- system2(py,c(shQuote(file.path(ext,"scripts/check_hankel.py")),shQuote(jf)),stdout=log,stderr=log)
    comp <- if(ret==0L && file.exists(jf)) jsonlite::read_json(jf,simplifyVector=TRUE) else NULL
    val <- if(is.null(comp)||!grepl("^optimal",comp$status)) Inf else abs(comp$objective-han$log$objective[1])
    add("Independent Hankel objective",val,1e-6,"CVXPY/Clarabel compared with strict constrained ADMM")
  } else add("Independent Hankel objective",NA_real_,1e-6,"Python CVXPY/Clarabel unavailable","optional_unavailable")
  cs <- cases[[1]]; obs <- seal_main(A$panel,cs); aux <- seal_aux(A$panel,cs,cfg)
  f <- cs[c("train","test","last")]; m <- main_fold(cs,f,obs,A$states,cfg)
  a <- aux_fold(m,aux,cs); nm <- m$n; na <- a$n
  add("Actual complete-case counts",max(abs(c(nm-19,na-1178,na/(na+nm)-62/63))),1e-12,"California outer policy fit")
  # Intentionally unbalance one source for the independent per-source computation.
  aux_partial <- aux[-1]; ap <- aux_fold(m,aux_partial,cs)
  nw <- nm+ap$n
  concat <- stats_of(c(m$ix,ap$ix),c(m$z,ap$z),m$g$p)
  parts <- split(aux_partial,by="state",keep.by=TRUE)
  by_source <- lapply(parts,function(d)stats_of(coord(m$g,d$state,d$year),(d$cigsale-m$center)/m$scale,m$g$p))
  ss <- stats_of(m$ix,m$z,m$g$p)
  by_source <- c(list(ss),by_source)
  sizes <- c(nm,vapply(parts,nrow,integer(1)))
  av <- Reduce(function(u,v)Map(`+`,u,v),Map(function(st,n)lapply(st,function(x)x*n/nw),by_source,sizes))
  mixed <- mix_stats(ss,stats_of(ap$ix,ap$z,m$g$p),ap$n/nw)
  add("Per-source and pooled Hessian, score and constant",max(abs(unlist(concat)-unlist(av)),abs(unlist(mixed)-unlist(av))),1e-11,
      "Raw concatenation vs individual mean losses weighted once by unequal n_g/n_w")
  e1 <- std(av,m$g,.08); e2 <- std(concat,m$g,.08)
  direct <- mean((c(m$z,ap$z)-e1$x[c(m$ix,ap$ix)])^2)+e1$log$lambda[1]*
    sum(svd(matrix(e1$x[m$g$index+1L],m$g$nr),nu=0,nv=0)$d)
  add("Size-based objective",abs(e1$log$objective[1]-direct),1e-9,"Direct raw concatenated normalized SSE plus the nuclear penalty")
  add("Size-based fits",deviation(e1$x,e2$x),1e-7,"Two independently formed objectives")
  if(cps[[cs$id]]$status=="success") {
    sizesel <- cps[[cs$id]]$result$selected[method=="Size_TL"]
    sol <- cps[[cs$id]]$result$solutions$outer_strict$solutions[[sizesel$id]]
    joined <- stats_of(c(m$ix,a$ix),c(m$z,a$z),m$g$p)
    B <- std(joined,m$g,sizesel$r1)$x
    D <- std(stats_of(m$ix,m$z-B[m$ix],m$g$p),m$g,sizesel$r2)$x
    add("SAMPLE_SIZE nested estimator",max(deviation(B,sol$B),deviation(D,sol$D)),2e-7,
        "Independent concatenated two-stage refit vs selected fixed/adaptive common branch")
    err1 <- sum((m$z-sol$B[m$ix]-sol$D[m$ix])^2)/nm
    err2 <- mean((sol$D[m$ix]-(m$z-sol$B[m$ix]))^2)
    add("Stage 2 residual identities",abs(err1-err2),1e-12,"Combined fit and target-residual losses")
  } else add("California outer algebra checks",Inf,0,"Full reference fit unavailable")
  allres <- lapply(cps,`[[`,"result")
  pred <- bind(lapply(allres,`[[`,"pred")); pred <- pred[ok==TRUE]
  add("Raw Stage 1 plus correction",deviation(pred$prediction,pred$stage1+pred$correction),1e-10,"All saved successful selected predictions")
  for(cs in cases) {
    cp <- cps[[cs$id]]$result
    folds <- c(inner_blocks(cs,cfg),list(cs[c("train","test","last")]))
    overlap <- unlist(lapply(folds,function(t)intersect(t$train,t$test)))
    if(cs$task=="donor_validation" && cfg$target %in% cs$aux) overlap <- c(overlap,0)
    add(paste("Mask",cs$id),length(overlap),0,"Target holdout is disjoint; clean donor cases exclude real California")
    if(!is.null(cp$weights) && nrow(cp$weights)>0L) {
      w <- cp$weights[,.(total=sum(weight),aux_total=sum(weight[source!="main"]),e=eta[1],low=min(weight)),by=.(fold,branch)]
      add(paste("Source weights",cs$id),max(abs(w$total-1),abs(w$aux_total-w$e),pmax(0,-w$low)),1e-12,
          "Per-source nonnegativity, simplex and auxiliary pool sums on each fold")
    }
    if(cs$task=="treated") {
      tr <- cp$pred[method=="Target_NNM" & role=="evaluation",prediction]
      add(paste("Unsupported treated columns",cs$id),deviation(tr,rep(0,length(cs$test))),1e-12,
          "Unstructured target-only predicts exactly zero in every held-out column")
      mask <- seal_aux(A$panel,cs,cfg)
      add(paste("Immutable Y0 pool",cs$id),abs(nrow(mask)-1197)+sum(mask$state==cfg$target & mask$year>=cfg$intervention),0,
          "All 12 observed treated cells excluded from auxiliary data, including inner and outer holdouts")
    }
  }
  for(id in c("CA_main","donor_Colorado")) {
    cs <- cps[[id]]$result$case; ref <- cps[[id]]$result
    if(cps[[id]]$status!="success") {add(paste("Label perturbation",id),Inf,0,"Reference fit unavailable");next}
    alt <- copy(A$panel); alt[state==cs$target & year %in% cs$test,cigsale:=98765+year*1.7]
    ref2 <- run_case(cs,seal_main(alt,cs),seal_aux(alt,cs,cfg),A$states,cfg)
    add(paste("Sealed labels and reselected configurations",id),
       as.integer(!identical(ref$selected$id,ref2$selected$id) || !isTRUE(all.equal(as.data.frame(ref$masks),as.data.frame(ref2$masks),check.attributes=FALSE))),0,
       "Finite replacement, full no-cache grid and refit, identical selected IDs and masks")
    refpred <- ref$pred[order(method,year)]
    newpred <- ref2$pred[order(method,year)]
    add(paste("Sealed labels, grid scores and predictions",id),max(deviation(refpred$prediction,newpred$prediction),
       deviation(ref$grid$mse,ref2$grid$mse)),1e-10,"All raw-scale CV MSEs and final predictions")
    alt[state %in% cs$aux,cigsale:=10000-year+seq_len(.N)/17]
    # R promises: evaluating the auxiliary argument in this branch raises immediately.
    one <- run_case(cs,seal_main(alt,cs),stop("Target-only accessed donors"),A$states,cfg,only=TRUE)
    t <- ref$grid[branch=="NO_TRANSFER"]; p <- refpred[method=="Target_NNM"]
    add(paste("Donor-blind NO_TRANSFER",id),max(deviation(p$prediction,one$pred$prediction),
       deviation(t$mse,one$grid$mse),as.numeric(ref$selected[method=="Target_NNM",id]!=one$selected$id)),1e-10,
       "Perturbed donor values, a forbidden auxiliary argument, identical target-only tuning and raw predictions")
  }
  result <- bind(checks); fwrite(result,file.path(out,"acceptance_checks.csv")); result
}
