# This script contains simulations for equivalence testing for 
# independent-samples t-tests. These analyses are a follow-up
# to Daniel Laken's blog post:
# http://daniellakens.blogspot.com/2016/05/absence-of-evidence-is-not-evidence-of.html
#
# This script was authored by Dr. Randy McCarthy
# any question can be sent to rmccarthy3@niu.edu 
################################################################################
# equivalence hypothesis testing simulations
################################################################################
nSims    <- 1000             # number of simulated experiments
n1       <- 100              # number of participants in group 1
n2       <- 100              # number of participants in group 2
pNil     <- numeric(nSims)   # storage bin for p-values for nill hypothesis
pMaxNil  <- numeric(nSims)   # storage bin for p-values for max of equivalence range
pMinNil  <- numeric(nSims)   # storage bin for p-values for min of equivalence range
d.eq     <- 0.5

for(i in 1:nSims){ #for each simulated experiment
  x <- rnorm(n = n1, mean = 0, sd = 1)  
  y <- rnorm(n = n2, mean = 0, sd = 1)  
  pNil[i]      <- t.test(x, y)$p.value   
  pMaxNil[i]   <- t.test(x,y, mu = d.eq, alternative = "less")$p.value 
  pMinNil[i]   <- t.test(x,y, mu = -1*d.eq, alternative = "greater")$p.value 
}
  
  #histograms of p-values 
  
  h <- hist(pNil, 
            breaks = 100,
            plot = FALSE)
  cuts <- cut(h$breaks, c(-Inf, 0.05, 1))
  plot(h, col = c("red", "green")[cuts],
       main = "Histogram of p-values: d=0, N=100",
       xlab = ("Observed p-value"))
  
  h <- hist(pMaxNil, 
            breaks = 100,
            plot = FALSE)
  cuts <- cut(h$breaks, c(-Inf, 0.05, 1))
  plot(h, col = c("red", "green")[cuts],
       main = "Histogram of p-values from maximum of equivalence range",
       xlab = ("Observed p-value"))
  
  h <- hist(pMinNil, 
            breaks = 100,
            plot = FALSE)
  cuts <- cut(h$breaks, c(-Inf, 0.05, 1))
  plot(h, col = c("red", "green")[cuts],
       main = "Histogram of p-values from minimum of equivalence range",
       xlab = ("Observed p-value"))
  
  # proportion of p-values less than .05
  type1 <- cat("the proportion of significant results from nil hypothesis is",
               (sum(pNil <= 0.05)/nSims*100),"%")
  
  lessThanMax <- cat("the proportion of results less 
                     than maximum of equivalence range is",
                    (sum(pMaxNil <= 0.05)/nSims*100),"%")
  
  moreThanMin <- cat("the proportion of results more 
                     than minimum of equivalence range is",
                     (sum(pMinNil <= 0.05)/nSims*100),"%")
  
  equivalent <- cat("the proportion of results classified as equivalent is",
                     (sum((pMaxNil <= 0.05) & (pMinNil <= 0.05))/nSims*100),"%")
  





