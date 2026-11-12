library(microbenchmark)
library(doParallel)

n.cores <- parallel::detectCores() - 2 # 12 logical cores - 2 for other stuff

#create the cluster
my.cluster <- parallel::makeCluster(
  n.cores, 
  type = "PSOCK"
)

#check cluster definition (optional)
print(my.cluster)

#register it to be used by %dopar%
doParallel::registerDoParallel(cl = my.cluster)

#check if it is registered (optional)
foreach::getDoParRegistered()

foreach::getDoParWorkers()

microbenchmark({
  x <-
    foreach(b=1:2, .combine='rbind') %:%
    foreach(a=1:5, .combine='c') %dopar% {
      paste(a, b, collapse = "")
    }
  x
},
times=1000)
