library(readr)
for(reg in c('linreg','logreg')){
  time.sim.summary <- data.frame()
  for(n in c(100, 500, 1000, 2000, 5000, 10000)){
    data = read_csv(paste0("~/GitHub/multiverse.evalues/simulations_oneoutcome/",reg,"/","time.sim.n",n,'.csv'), show_col_types = FALSE)
    time.sim.summary = rbind(time.sim.summary,c(n,apply(data[,c(1,2,4)],2,median)))
  }
  colnames(time.sim.summary) = c('n','softrank', 'uni.mixt', 'calib')
  cat(reg,'\n')
  cat('-------------\n')
  print(round(time.sim.summary,3))
  cat('\n')
}
