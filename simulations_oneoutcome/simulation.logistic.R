library(mvtnorm)
library(parallel)
setwd("~/GitHub/multiverse.evalues/")
source('routines.R')
set.seed(35)

## Helper function to simulate logistic regression data
sim.logistic = function(n,p,beta,cov){
  x = rmvnorm(n, mean=rep(0,p),cov)
  x <- x %*% diag(1/sqrt(diag(t(x) %*% x)/n))
  if(p<=26){
    colnames(x) = LETTERS[1:p]
  }else{
    colnames(x) = sprintf('X%s',1:p)
  }
  
  y = rbinom(n,1, 1/(1+exp(-x %*% beta )))
  datareg = data.frame(y=y)
  datareg = cbind(datareg, x)
  return(datareg)
}

# simulation parameters
p.sim=10
beta = c(0, 0.05, 0.1, 0.15, 0.2, 0.25, 0.3, 0.5, 0.75, 1)
cov = matrix(rep(0.5,p.sim*p.sim), ncol=p.sim)
diag(cov) = rep(1,p.sim)
nb.sim = 1000

# initialize storage objects
summary.mixt.res = data.frame()
summary.soft.res = data.frame()
summary.bf.res = data.frame()
summary.p.values.res = data.frame()
summary.calib1.res = data.frame()
summary.calib2.res = data.frame()
summary.calib3.res = data.frame()
summary.calib4.res = data.frame()
summary.time.res = data.frame()
time.res = data.frame()

for(n.sim in c(100, 500, 1000, 2000, 5000, 10000)){ #n.sim=100
  t0<- Sys.time()
  cat('\n------- n =',n.sim,'--------\n')
  # initialize storage objects
  softrankevalues.res= data.frame()
  mixtevalues.res= data.frame()
  bf.res = data.frame()
  p.values.res = data.frame()
  calib1.res = data.frame()
  calib2.res = data.frame()
  calib3.res = data.frame()
  calib4.res = data.frame()
  
  cl <- makeCluster(detectCores() - 1L)
  on.exit(stopCluster(cl), add = TRUE)
  clusterExport(cl, c("n.sim", "p.sim", "beta", "cov","sim.logistic","hypsupp"
                      ))
  clusterEvalQ(cl, library(mvtnorm))
  results <- parLapply(cl, seq_len(nb.sim), function(i) {
    # if(i %% 100 ==0){
    #   cat('\n------------- simulation',i,'--------------\n')
    # }
    source('routines.R')
    # simulate data
    datareg = sim.logistic(n=n.sim,p=p.sim, beta, cov)
    
    # construct formula
    my.formula.string = paste('y', "~", paste(colnames(datareg[,-1]), collapse = " + "))
    my.formula= as.formula(my.formula.string)
    
    # compute evalues, BF
    supp.stats = hypsupp(formula=my.formula, data=datareg, family='binomial', 
                         softrank=TRUE, mixtevalue=TRUE, BF=FALSE, p.to.e = TRUE)
    return(supp.stats)
    })
    
  # store universal mixture evalues
  mixtevalues.res = as.data.frame(t(do.call(cbind,lapply(results, function(res) res$stats["logmixtevalue"]))))
  colnames(mixtevalues.res) = results[[1]]$stats$var
  
  # store soft rank evalues
  softrankevalues.res = as.data.frame(t(do.call(cbind,lapply(results, function(res) res$stats["logsoftevalue"]))))
  colnames(softrankevalues.res) = results[[1]]$stats$var
  
  # store BF
  # bf.res = as.data.frame(t(do.call(cbind,lapply(results, function(df) df["logBF"]))))
  # colnames(bf.res) = results[[1]]$stats$var
  
  # store p.values
  p.values.res = as.data.frame(t(do.call(cbind,lapply(results, function(res) res$stats["anov.pvalue"]))))
  colnames(p.values.res) = results[[1]]$stats$var
  
  # store calibrated e-values (calibrator 1)
  calib1.res = as.data.frame(t(do.call(cbind,lapply(results, function(res) res$stats["logcalib1"]))))
  colnames(calib1.res) = results[[1]]$stats$var
  
  # store calibrated e-values (calibrator 2)
  calib2.res = as.data.frame(t(do.call(cbind,lapply(results, function(res) res$stats["logcalib2"]))))
  colnames(calib2.res) = results[[1]]$stats$var
  
  # store calibrated e-values (calibrator 3)
  calib3.res = as.data.frame(t(do.call(cbind,lapply(results, function(res) res$stats["logcalib3"]))))
  colnames(calib3.res) = results[[1]]$stats$var
  
  # store calibrated e-values (calibrator 4)
  calib4.res = as.data.frame(t(do.call(cbind,lapply(results, function(res) res$stats["logcalib4"]))))
  colnames(calib4.res) = results[[1]]$stats$var
  
  # store e-value computation time 
  time.res = as.data.frame(do.call(rbind,lapply(results, function(res) res$time)))
    
  
  # Saving output for each sample size
  softrankevalues.res$sim = 1:nb.sim
  softrankevalues.res$n = rep(n.sim, nrow(softrankevalues.res))
  write.csv(softrankevalues.res,paste0('simulations_oneoutcome/logreg/logsoftevalues.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.soft.sim = as.matrix(t(colMeans(softrankevalues.res)))
  summary.soft.res = rbind(summary.soft.res, summary.soft.sim)
  
  mixtevalues.res$sim = 1:nb.sim
  mixtevalues.res$n = rep(n.sim, nrow(mixtevalues.res))
  write.csv(mixtevalues.res,paste0('simulations_oneoutcome/logreg/logmixtevalues.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.mixt.sim = as.matrix(t(colMeans(mixtevalues.res)))
  summary.mixt.res = rbind(summary.mixt.res, summary.mixt.sim)
  
  # bf.res$sim = 1:nb.sim
  # bf.res$n = rep(n.sim, nrow(bf.res))
  # write.csv(bf.res,paste0('simulations/logreg/logbf.sim.n',n.sim,'.csv'),row.names = FALSE)
  # summary.sim.bf = as.matrix(t(colMeans(bf.res)))
  # summary.bf.res = rbind(summary.bf.res, summary.sim.bf)
  
  p.values.res$sim = 1:nb.sim
  p.values.res$n = rep(n.sim, nrow(p.values.res))
  write.csv(p.values.res,paste0('simulations_oneoutcome/logreg/p.values.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.sim.p.values = as.matrix(t(colMeans(p.values.res)))
  summary.p.values.res = rbind(summary.p.values.res, summary.sim.p.values)
  
  calib1.res$sim = 1:nb.sim
  calib1.res$n = rep(n.sim, nrow(calib1.res))
  write.csv(calib1.res,paste0('simulations_oneoutcome/logreg/logcalib1.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.sim.calib1 = as.matrix(t(colMeans(calib1.res)))
  summary.calib1.res = rbind(summary.calib1.res, summary.sim.calib1)
  
  calib2.res$sim = 1:nb.sim
  calib2.res$n = rep(n.sim, nrow(calib2.res))
  write.csv(calib2.res,paste0('simulations_oneoutcome/logreg/logcalib2.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.sim.calib2 = as.matrix(t(colMeans(calib2.res)))
  summary.calib2.res = rbind(summary.calib2.res, summary.sim.calib2)
  
  calib3.res$sim = 1:nb.sim
  calib3.res$n = rep(n.sim, nrow(calib3.res))
  write.csv(calib3.res,paste0('simulations_oneoutcome/logreg/logcalib3.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.sim.calib3 = as.matrix(t(colMeans(calib3.res)))
  summary.calib3.res = rbind(summary.calib3.res, summary.sim.calib3)
  
  calib4.res$sim = 1:nb.sim
  calib4.res$n = rep(n.sim, nrow(calib4.res))
  write.csv(calib4.res,paste0('simulations_oneoutcome/logreg/logcalib4.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.sim.calib4 = as.matrix(t(colMeans(calib4.res)))
  summary.calib4.res = rbind(summary.calib4.res, summary.sim.calib4)
  
  time.res$sim = 1:nb.sim
  time.res$n = rep(n.sim, nrow(time.res))
  write.csv(time.res,paste0('simulations_oneoutcome/logreg/time.sim.n',n.sim,'.csv'),row.names = FALSE)
  summary.sim.time = as.matrix(t(colMeans(time.res)))
  summary.time.res = rbind(summary.time.res, summary.sim.time)
  t1<- Sys.time()
  cat(difftime(t1,t0,units='min'),'minutes to run simulations')
}

# Saving global output
write.csv(summary.mixt.res,paste0('simulations_oneoutcome/logreg/summaries.logmixt.sim.csv'),row.names = FALSE)
write.csv(summary.soft.res,paste0('simulations_oneoutcome/logreg/summaries.logsoft.sim.csv'),row.names = FALSE)
#write.csv(summary.bf.res,paste0('simulations/logreg/summaries.logbf.sim.csv'),row.names = FALSE)
write.csv(summary.p.values.res,paste0('simulations_oneoutcome/logreg/summaries.pvalues.sim.csv'),row.names = FALSE)
write.csv(summary.calib1.res,paste0('simulations_oneoutcome/logreg/summaries.logcalib1.sim.csv'),row.names = FALSE)
write.csv(summary.calib2.res,paste0('simulations_oneoutcome/logreg/summaries.logcalib2.sim.csv'),row.names = FALSE)
write.csv(summary.calib3.res,paste0('simulations_oneoutcome/logreg/summaries.logcalib3.sim.csv'),row.names = FALSE)
write.csv(summary.calib4.res,paste0('simulations_oneoutcome/logreg/summaries.logcalib4.sim.csv'),row.names = FALSE)
write.csv(summary.time.res,paste0('simulations_oneoutcome/logreg/summaries.time.sim.csv'),row.names = FALSE)


summary.mixt.res$type='mixt'
summary.soft.res$type='soft'
#summary.bf.res$type='bf'
summary.p.values.res$type='pvalues'
summary.calib1.res$type='calib1'
summary.calib2.res$type='calib2'
summary.calib3.res$type='calib3'
summary.calib4.res$type='calib4'
summary.all.res=rbind(summary.mixt.res,
                      summary.soft.res,
                      #summary.bf.res,
                      summary.p.values.res,
                      summary.calib1.res,
                      summary.calib2.res,
                      summary.calib3.res,
                      summary.calib4.res)
write.csv(summary.all.res,'simulations_oneoutcome/logreg/summaries.all.csv',row.names = FALSE)
