library(MASS)
library(mvtnorm)
library(mclust)
library(jsonlite)

#parameters:

# the type of Gaussian to fit (see page 81 of
# http://cran.r-project.org/web/packages/mclust/mclust.pdf)
model <- "XXX" 
# the number of variables considered. The data is ordered
# from important to less important. The first bin will contain more
# informative bins than 12th, etc. vars considers the number of bins
# (starting at 1) to be considered.
vars <- 8
# the minimum number of data points required to be considered a meter
minN <- 15

# fit all meters
fitAll <- function (file, out){
  a <- read.csv(file)               # read data
  m <- unique(a$meter)              # all meters
  f <- as.data.frame(table(a$meter)) # Frequency of the different meters
  n <- sum(f$Freq)
  l <- list()                       # result list
  for (i in m){
    name <- toString(i)
    dat  <- selMeter(a,name)        # select the right portion of the data
    if (length(dat[,1]) > minN){    # do we have enough data?
      print(name)
      # code the name of the meter such that it can be easy be parsed as json
      m <- sapply(strsplit(name, "/"),as.numeric)
      p <- f$Freq[f$Var1==name] / n
      # and add the meter as a pair
      l[[i]] <- c(fitMVPDF(dat),prior=p, meter=list(c(m[1,1],m[2,1])))
    }
  }
  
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
selMeter <- function (dat, name) {
  return (dat[dat$meter==name,][,c(2:(vars+1))])
}

# fit multi variate Gaussian to data
fitMVPDF <- function (x){
  fit <- mvn(modelName = model, x)
  l <- list( mu = fit$parameters$mean[,1], sigma = fit$parameters$variance$Sigma, inv_sigma = ginv(fit$parameters$variance$Sigma))
  return(l)
}

# Returns the fit for a specific meter for manual inspection
getFit <- function (x, file, fitmeter){
  a <- read.csv(file)    # read data
  m <- unique(a$meter)   # all meters
  l <- list()            # result list
  for (i in m){
    name <- toString(i)
    if(name==fitmeter){
      dat  <- selMeter(a,name)              # select the right portion of the data
      if (length(dat[,1]) > minN){          # do we have enough data?
        l <- mvn(modelName = model,dat)
      } 
    }
  }
  return(dmvnorm(x, mean = l$parameters$mean[,1], sigma = l$parameters$variance$Sigma, log=FALSE))
}
