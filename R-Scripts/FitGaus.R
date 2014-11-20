library(MASS)
library(mvtnorm)
library(mclust)
library(jsonlite)

#parameters:

# the type of Gaussian to fit (see page 81 of
# http://cran.r-project.org/web/packages/mclust/mclust.pdf)
model <- "XXX" 

# fit all meters
fitAll <- function (file,meter,sel,out){
  a <- read.csv(file)               # read data
  #m <- unique(a$meter)              # all meters
  f <- as.data.frame(table(a$meter)) # Frequency of the different meters
  n <- sum(f$Freq)
  l <- list()                       # result list
  #for (i in m){
  #name <- toString(i)
  dat  <- selMeter(a,meter,sel)        # select the right portion of the data
  #print(meter)
  
  # code the name of the meter such that it can be easy be parsed as json
  m <- sapply(strsplit(meter, "/"),as.numeric)
  p <- f$Freq[f$Var1==meter] / n
  
  # and add the meter as a pair
  l[[meter]] <- c(fitMVPDF(dat),prior=p, meter=list(c(m[1,1],m[2,1])))
    
  
  # if an output file is provided print the json
  if(!missing(out)) {
    cat(toJSON(unname(l), digits = 20, pretty =TRUE), file=out)
    print("written json file: ")
    print(out)
  }
  return(l)      # remove the labels from the list and return the results 
}

# In case the data is organised as: "3/4", 0.2,0.9, ... etc. 
# This function will select the data based on the meter 
selMeter <- function (dat, name, sel) {
  return (dat[dat$meter==name,][,sel])
}

# fit multi variate Gaussian to data
fitMVPDF <- function (x){
  fit <- mvn(modelName = model, x)
  l <- list( mu = fit$parameters$mean[,1], sigma = fit$parameters$variance$Sigma, inv_sigma = ginv(fit$parameters$variance$Sigma))
  return(l)
}
