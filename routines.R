#### Helper functions ####

drop_one_formulas <- function(formula,vars) {
  tt <- terms(formula)
  response <- as.character(attr(tt, "variables"))[2]
  terms <- attr(tt, "term.labels")
  minterms = terms[terms%in%vars]
  
  lapply(minterms, function(minterm) {
    rhs <- terms[-which(terms == minterm)]
    
    if (length(rhs) == 0) {
      as.formula(paste(response, "~ 1"))
    } else {
      as.formula(paste(response, "~", paste(rhs, collapse = " + ")))
    }
  })
}

permuted.LRT = function(formula,x1,family,data,e,x1hat,y.rest.form){
  eperm= sample(e, size=length(e), replace=FALSE)
  x1tilde= x1hat + eperm
  data.perm =  data
  data.perm[x1] =  x1tilde
  llik= logLik(glm(formula,family,data.perm))#-logLik(glm(y.rest.form,family,data.perm))
  return(llik)
}

lmResPerm.onevar = function(x1, formula, data, family, B=5000){
  if(!require(parallel)){
    install.packages("parallel")
    library(parallel)
  }
  tt <- terms(formula)
  terms <- attr(tt, "term.labels")
  response <- as.character(attr(tt, "variables"))[2]
  rest = terms[-which(terms == x1)]
  x1.rest.form = as.formula(paste(x1, "~", paste(rest, collapse = " + ")))
  y.rest.form = as.formula(paste(response, "~", paste(rest, collapse = " + ")))
  
  fit= glm(x1.rest.form, 'gaussian',data)
  x1hat= predict(fit)
  e= residuals(fit)
  bperm= double(B)
  mc= detectCores()-1
  cl <- makeCluster(mc)
  clusterExport(cl, c('formula','x1','family','data','e','x1hat','permuted.LRT','y.rest.form'),
                envir = environment())
  bperm = parLapply(cl, 1:B,fun=function(i) permuted.LRT(formula,x1,family,data,e,x1hat,y.rest.form))
  stopCluster(cl)
  # for (b in 1:B) {
  #   eperm= sample(e, size=length(e), replace=FALSE)
  #   x1tilde= x1hat + eperm
  #   data.perm =  data
  #   data.perm[x1] =  x1tilde
  #   bperm[b]= exp(logLik(glm(formula,family,data.perm))-logLik(glm(y.rest.form,family,data.perm)))
  # }
  eval = sum(exp(unlist(bperm)-logLik(glm(formula,family,data))))^(-1)#-logLik(glm(y.rest.form,family,data)))
  logeval = log(eval)
  return(c(eval,logeval))  
}

logcalib1 = function(p){
  return(log((1-p+p*log(p))/(p*log(p)^2)))
}

logcalib2 = function(p){
  return(log(2*(1-p)))
}

logcalib3 = function(p){
  return(log(p^(-1/2)-1))
}

logcalib4 = function(p){
  return(log(-log(p)))
}


logcalib1_logp = function(log_p) {
  # p = exp(log_p)
  # Numerically stable equivalent formulas:
  # If log_p is highly negative (p -> 0), the numerator approaches 1.
  # We use log1p or algebraic expansions to robustly handle when p is close to 1 or 0.
  
  terme_log_p <- log_p
  terme_p <- exp(log_p)
  
  # log(1 - p + p*log(p)) - log(p) - 2*log(|log(p)|)
  # To prevent issues when p = 0, we use the expanded log form directly:
  log_num <- log(1 - terme_p + terme_p * terme_log_p)
  log_den <- terme_log_p + 2 * log(abs(terme_log_p))
  
  return(log_num - log_den)
}

# Calibrator 2
logcalib2_logp = function(log_p) {
  # log(2 * (1 - p)) = log(2) + log(1 - exp(log_p))
  # We use -expm1(log_p) which accurately evaluates 1 - exp(log_p) without cancellation errors
  return(log(2) + log(-expm1(log_p)))
}

# Calibrator 3
logcalib3_logp = function(log_p) {
  # Computes log(p^(-1/2) - 1) = log(exp(-0.5 * log_p) - 1)
  # Since log1mexp(x) = log(1 - exp(-x)), we have
  # x + log1mexp(x) = log(exp(x) * (1 - exp(-x))) = log(exp(x) - 1)
  x = -0.5 * log_p
  return(x + Rmpfr::log1mexp(x))   # x + log(1 - exp(-x))
}


# Calibrator 4
logcalib4_logp = function(log_p) {
  return(log(abs(log_p))) # log(-log(p)) is the log of abs(log_p)
}


# Computes the p-value and a range of evalues (soft rank, universal mixture, 4 types of calibrated evalues) for 
# for the regression coefficients of variables specified in argument vars
hypsupp = function(formula, data, family, vars=NA, softrank=TRUE, mixtevalue=FALSE, BF=FALSE, 
                   p.to.e=FALSE, logpvalue=FALSE){
  if(!require(modelSelection)){
    install.packages("modelSelection")
    library(modelSelection)
  }
  
  # Fit the MLE of the regression under full model (with all variables)
  family.glm = family
  if(family.glm=='normal'){family.glm='gaussian'}
  glm.fitfull = glm(formula=formula, data=data, family=family.glm)
  
  ## List of small models, minus 1 variable
  if(sum(is.na(vars))!=0){vars=attr(terms(formula), "term.labels")}  
  list.modelsminus1 = drop_one_formulas(formula,vars)
  names(list.modelsminus1) = sprintf('min%s',vars)
  
  # create storage object
  hypsupp = data.frame(modname = names(list.modelsminus1), var = vars)
  
  # Get the marginal likelihood of the regression under full model and zellner unit information prior
  if(mixtevalue | BF){
    t0.fullmllik <- Sys.time()
    full.marg.llik = marginalLikelihood(y=formula, data=data, family=family, 
                                        priorCoef = zellnerprior())
    t1.fullmllik <- Sys.time()
    time.fullmllik = as.double(t1.fullmllik - t0.fullmllik, units = "secs")
  }
  
  # Get the softrank e-value
  if(softrank){
    hypsupp['softevalue']=rep(NA,length(list.modelsminus1))
    hypsupp['logsoftevalue']=rep(NA,length(list.modelsminus1))
    t0.softrank <- Sys.time()
    for(i in 1:length(vars)){
      hypsupp[i,c('softevalue','logsoftevalue')]=lmResPerm.onevar(vars[i], formula=formula,
                                                                  data=data, 
                                                                  family=family.glm, 
                                                                  B=5000)
    }
    t1.softrank <- Sys.time()
    time.softrank = as.double((t1.softrank - t0.softrank)/length(list.modelsminus1), units = "secs")
  }
  
  # Get the universal mixture e-value
  if(mixtevalue){
    ## MLE log likelihood for small models
    hypsupp['mle.llik']=rep(NA,length(list.modelsminus1))
    t0.mixt <- Sys.time()
    for(i in 1:length(list.modelsminus1)){
      glm.fitmin = glm(formula = list.modelsminus1[[i]], data=data, family=family.glm)
      hypsupp$mle.llik[i] = as.numeric(logLik(glm.fitmin))
    }
    hypsupp['mixtevalue'] =  exp(full.marg.llik-hypsupp['mle.llik'])
    t1.mixt <- Sys.time()
    time.mixt = as.double((t1.mixt - t0.mixt)/length(list.modelsminus1), units = "secs") + time.fullmllik
    hypsupp['logmixtevalue'] =  full.marg.llik-hypsupp['mle.llik']
  }
  
  # Get the Bayes factor
  if(BF){
    hypsupp['marg.llik'] = rep(NA,length(list.modelsminus1))
    
    ## marginal loglik for small model- zellner unit information prior
    t0.bf <- Sys.time()
    for(i in 1:length(list.modelsminus1)){
      hypsupp$marg.llik[i] = marginalLikelihood(y=list.modelsminus1[[i]], 
                                                data = data, family=family, priorCoef = zellnerprior())
    }
    hypsupp['BF'] = exp(full.marg.llik-hypsupp['marg.llik'])
    t1.bf <- Sys.time()
    time.bf = as.double((t1.bf - t0.bf)/length(list.modelsminus1), units = "secs") + time.fullmllik
    hypsupp['logBF'] = full.marg.llik-hypsupp['marg.llik']
  }
  
  # Get the calibrated e-values
  if(p.to.e){
    hypsupp['anov.pvalue'] = rep(NA,length(list.modelsminus1))
    hypsupp['logcalib1'] = rep(NA,length(list.modelsminus1))
    hypsupp['logcalib2'] = rep(NA,length(list.modelsminus1))
    hypsupp['logcalib3'] = rep(NA,length(list.modelsminus1))
    hypsupp['logcalib4'] = rep(NA,length(list.modelsminus1))
    
    ## MLE fit for full model
    t0.calib <- Sys.time()
    for(i in 1:length(list.modelsminus1)){
      glm.fitmin = glm(formula = list.modelsminus1[[i]], data=data, family=family.glm)
      if(family.glm=='gaussian'){
        res_anova  <- anova(glm.fitmin, glm.fitfull, test='F')
        F_stat  <- res_anova$F[2]
        df1     <- abs(res_anova$Df[2])
        df2     <- res_anova$`Resid. Df`[2]
        if (logpvalue) {
          hypsupp$anov.logpvalue[i] <- pf(F_stat, df1 = df1, df2 = df2, lower.tail = FALSE, log.p = TRUE)          
        } else {
          hypsupp$anov.pvalue[i]= pf(F_stat, df1 = df1, df2 = df2, lower.tail = FALSE, log.p = FALSE)
        }
      }
      if(family.glm=='binomial'){
        res_anova = anova(glm.fitfull,glm.fitmin)
        dev_diff <- abs(res_anova$Deviance[2])
        df_diff  <- abs(res_anova$Df[2])
        if (logpvalue) {
          hypsupp$anov.logpvalue[i] <- pchisq(dev_diff, df = df_diff, lower.tail = FALSE, log.p = TRUE)
        } else {
          hypsupp$anov.pvalue[i]= pchisq(dev_diff, df = df_diff, lower.tail = FALSE, log.p = FALSE)        
        }
      }
      if(logpvalue) {
        hypsupp$logcalib1[i] = logcalib1_logp(hypsupp$anov.logpvalue[i])
        hypsupp$logcalib2[i] = logcalib2_logp(hypsupp$anov.logpvalue[i])
        hypsupp$logcalib3[i] = logcalib3_logp(hypsupp$anov.logpvalue[i])
        hypsupp$logcalib4[i] = logcalib4_logp(hypsupp$anov.logpvalue[i])
        
      } else {
        hypsupp$logcalib1[i] = logcalib1(hypsupp$anov.pvalue[i])
        hypsupp$logcalib2[i] = logcalib2(hypsupp$anov.pvalue[i])
        hypsupp$logcalib3[i] = logcalib3(hypsupp$anov.pvalue[i])
        hypsupp$logcalib4[i] = logcalib4(hypsupp$anov.pvalue[i])
      }
    }
    t1.calib <- Sys.time()
    time.calib = as.double((t1.calib - t0.calib)/length(list.modelsminus1), units = "secs")
  }
  res = hypsupp[,-which(colnames(hypsupp)%in%c('mle.llik','marg.llik','modname'))] 
  if (logpvalue) res$anov.pvalue = exp(res$anov.logpvalue)
  
  supp.time = data.frame(softrank = ifelse(softrank,time.softrank,NA), 
                         uni.mixt= ifelse(mixtevalue,time.mixt,NA), 
                         bf=ifelse(BF,time.bf,NA), 
                         calib=ifelse(p.to.e,time.calib,NA))
  return(list(stats = res, all.res = hypsupp, glm.full=glm.fitfull, time = supp.time))
}

# Computes the  e-confidence interval (calib1) for 
# for the regression coefficients of variables specified in argument vars
e.conf.int = function(vars=NA, formula, data, family, level, grid.up.width = 10, grid.low.width = 10){
  family.glm = family
  if(family.glm=='normal'){family.glm='gaussian'}
  glm.fitfull = glm(formula=formula, data=data, family=family.glm)
  
  if(sum(is.na(vars))!=0){vars=attr(terms(formula), "term.labels")}
  
  conf.int.vars = data.frame(var=vars, down=rep(NA,length(vars)), up=rep(NA,length(vars)))
  for(i in 1:length(vars)){
    var = vars[i]
    start = confint(glm.fitfull,level=1-level,parm=var)
    names(start) = c("low", 'up')
    grid.up = seq(from = start[2], to = start[2]+max(grid.up.width*abs(start[1]),0.5), by = 0.01)
    is.not.rejected.up = TRUE
    i.up = 0
    while(is.not.rejected.up){
      i.up = i.up +1
      if(i.up > length(grid.up)){is.not.rejected.up = TRUE; break}
      loge.val= get.e.value.nonzero(grid.up[i.up], var, formula, data, family.glm, full.model=glm.fitfull)
      if(is.na(loge.val)){
        print('e-val is na')
        is.not.rejected.up = TRUE; next
      } else {
        if(is.na(exp(loge.val))){
          is.not.rejected.up = FALSE
        }
        else {
          is.not.rejected.up = exp(loge.val) < 1/level
        }
      }
      
    }
    
    grid.down = seq(from = start[1], to = start[1]-max(grid.low.width*abs(start[1]),0.5), by = -0.01)
    is.not.rejected.down = TRUE
    i.down = 0
    while(is.not.rejected.down){
      i.down = i.down +1
      if(i.down > length(grid.down)){is.not.rejected.down = TRUE; break}
      loge.val= get.e.value.nonzero(grid.down[i.down], var, formula, data, family.glm, full.model=glm.fitfull)
      if(is.na(loge.val)){
        print('e-val is na')
        is.not.rejected.down = TRUE; next
      } else{
        if(is.na(exp(loge.val))){
          is.not.rejected.down = FALSE
        }
        else {
          is.not.rejected.down = exp(loge.val) < 1/level
        }
      }
    }
    down = ifelse(!is.not.rejected.down,grid.down[i.down],NA)
    up = ifelse(!is.not.rejected.up,grid.up[i.up],NA)
    conf.int.vars[i,] = c(var, down, up)
  }
  return(conf.int.vars)
}

get.e.value.nonzero = function(beta0, var, formula, data, family, full.model){
  
  family.glm = family
  if(family.glm=='normal'){family.glm='gaussian'}
  
  tt <- terms(formula)
  response <- as.character(attr(tt, "variables"))[2]
  terms <- attr(tt, "term.labels")
  
  rhs <- terms[-which(terms == var)]
  const.model = as.formula(paste(response, "~", '1+offset(', beta0, '*', var, ') +', paste(rhs, collapse = " + ")))
  
  if(family.glm=='gaussian'){
    glm.fitconst = glm(formula = const.model, data=data, family="gaussian")
    res_anova  <- anova(full.model,glm.fitconst, test='F')
    F_stat  <- res_anova$F[2]
    df1     <- abs(res_anova$Df[2])
    df2     <- res_anova$`Resid. Df`[2]
    return(logcalib1(pf(F_stat, df1 = df1, df2 = df2, lower.tail = FALSE, log.p = FALSE)))
  }
  if(family.glm=='binomial'){
    glm.fitconst = glm(formula = const.model, data=data, family=binomial(link="logit"))
    res_anova = anova(full.model,glm.fitconst)
    dev_diff <- abs(res_anova$Deviance[2])
    df_diff  <- abs(res_anova$Df[2])
    return(logcalib1(pchisq(dev_diff, df = df_diff, lower.tail = FALSE, log.p = FALSE)))
  }
}


eBH = function(evalues,hyp,level){
  evalues.df = data.frame(hyp=hyp,evalue=evalues)
  evalues.df = evalues.df[order(evalues.df[,'evalue'],decreasing = TRUE),]
  rank = 1:nrow(evalues.df)
  evalues.df['BHcrit'] = evalues.df[,'evalue']*rank/nrow(evalues.df) >= (1/level)
  k.star = ifelse(max(evalues.df['BHcrit']==TRUE)>0,max(rank[evalues.df['BHcrit']==TRUE]),
                  0)
  evalues.df['rejected'] = 1:nrow(evalues.df) <= k.star
  return(evalues.df)
}

eBH.ksmall = function(evalues,hyp,level){
  if(mean(evalues)<1/level){
    evalues.df = data.frame(hyp=hyp,evalue=evalues)
    evalues.df['rejected'] = rep('FALSE',nrow(evalues.df))
  } else {
    evalues.df = eBH(evalues,hyp,level)
  }
  return(evalues.df)
}

compute_cebh_discovery_set <- function(E, hyp, alpha) {
  K <- length(E)
  ebh_init = eBH(E ,hyp, alpha)
  R_ebh <- ebh_init[ebh_init['rejected']==TRUE,]
  ebh_k <- sum(ebh_init['rejected']==TRUE)
  
  sorted_idx <- order(E, decreasing = TRUE)
  E_sorted <- E[sorted_idx]
  
  E_prefix_sum <- cumsum(E_sorted)
  E_suffix_sum <- cumsum(rev(E_sorted))
  
  res_env <- new.env(hash = TRUE, parent = emptyenv())
  
  get_r_of_k <- function(r, k) {
    key <- paste(r, k, sep = "_")
    if (!exists(key, envir = res_env, inherits = FALSE)) {
      assign(key, sum(E_sorted[(k - r + 1):k]), envir = res_env)
    }
    get(key, envir = res_env, inherits = FALSE)
  }
  
  get_evalue_fdp <- function(k, r, m) {
    rejected_sum <- get_r_of_k(r, k)
    
    nonreject_sum <- if (m > r) {
      E_suffix_sum[m - r]
    } else {
      0
    }
    
    evalue <- (rejected_sum + nonreject_sum) / m
    fdp <- r / k
    
    list(evalue = evalue, fdp = fdp)
  }
  
  check_e_safety <- function(k, r, m) {
    vals <- get_evalue_fdp(k, r, m)
    vals$fdp <= alpha * vals$evalue
  }
  
  for (k in seq(K, ebh_k + 1, by = -1)) {
    valid <- TRUE
    
    for (r in seq_len(k)) {
      for (m in r:(r + K - k)) {
        if (!check_e_safety(k, r, m)) {
          valid <- FALSE
          break
        }
      }
      
      if (!valid) break
    }
    
    if (valid) {
      return(sorted_idx[seq_len(k)])
    }
  }
  
  R_ebh
}
