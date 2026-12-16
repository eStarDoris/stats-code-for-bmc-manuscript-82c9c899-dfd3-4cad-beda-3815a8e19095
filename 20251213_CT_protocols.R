# 0 Environment, working directory, and packages----
# Clean the environment
rm(list = ls())

# Set the working directory
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

# Install the packages
if(!require(pacman))install.packages("pacman")
library(pacman)
p_load(rio,tidyverse,table1,skimr,dplyr,tidyr)

file.date <- format(Sys.Date(), "%Y%m%d")
file.time <- format(Sys.time(), "%H%M%S")
project <- 'Fs'
PI <- 'WKX'
file.suffix <- paste0(project, '_', PI, '_', file.date, '_', file.time)

# 1 Data preparation----
list.files()
data <- import("20251213_Stat_data.xlsx")
names(data)
factor.col.names <- c("Sex", "Location", "Pathology", "Manufacturer" ,
                      "ManufacturerModelName", "GroundTruth_Class",
                      "AI_Class" , "FS_Class"  )
data[,factor.col.names] <- lapply(data[,factor.col.names], as.factor)

numeric.col.names <- c("Age","MaxDiameter", "Volume" ,"SliceThickness","KVP",                  
                       "XrayTubeCurrent" , "ExposureTime","Exposure" ,"SpiralPitchFactor", "AI_Prob" )
data[,numeric.col.names] <- lapply(data[,numeric.col.names], as.numeric)


# 3 Test the normal distribution of Age----
## 3.1 QQ plot----
for (i in 1:length(numeric.col.names)) {
  y <- data[,numeric.col.names[i]]
  yname <- numeric.col.names[i]
  variable.number <- length(numeric.col.names)
  qqnorm(y, 
         main = paste(variable.number,'-',i,' ','Normal Q-Q Plot For ', yname),
         xlab = 'Theoretical Quantiles', 
         ylab = 'Sample Quantiles',
         plot.it = TRUE)
  qqline(y, col = 'Purple', lwd = 3)
}


## 3.2 KS test (Kolmogorov-Smirnov) ----
# large sample size
KStest <- NA
Var.name <- NA
for (i in 1:length(numeric.col.names)) {
  Var <- data[,numeric.col.names[i]]
  Var.name[i] <- numeric.col.names[i]
  test <- ks.test(Var,'pnorm')
  KStest[i] <- test$p.value
}
output <- rbind(Var.name, KStest)
table_KStest <- t(output)

file.type <- 'norm_test'
write.csv(table_KStest,
          paste0('table_x_', file.type,'_', file.suffix, '.csv'))

# 4 Tables----
attach(data)
rndr <- function(x,name,...){
  if(!is.numeric(x))return(render.categorical.default(x))
  what <- switch(name,
                 Age ="Median [Q1, Q3]",
                 ReconstructionDiameter = "Median [Q1, Q3]",
                 SliceThickness = "Median [Q1, Q3]",
                 SliceSpacing = "Median [Q1, Q3]",
                 PixelSpacing = "Median [Q1, Q3]",
                 XrayTubeCurrent = "Median [Q1, Q3]",
                 KVP = "Median [Q1, Q3]",
                 DiceLeft = "Median [Q1, Q3]",
                 PredictionLeft = "Median [Q1, Q3]",
                 DiceRight = "Median [Q1, Q3]",
                 PredictionRight = "Median [Q1, Q3]",
                 ExposureTime = "Median [Q1, Q3]",
                 SpiralPitchFactor = "Median [Q1, Q3]",
                 Exposure = "Median [Q1, Q3]")
  parse.abbrev.render.code(c("", what))(x)
}

pvalue <- function(x, ...) {
  y <- unlist(x)
  g <- factor(rep(1:length(x), times=sapply(x, length)))
  if (is.numeric(y)) {
    p <- kruskal.test(y ~ g)$p.value
  } else {
    p <- chisq.test(table(y, g))$p.value
  }
  c("", sub("<", "&lt;", format.pval(p, digits=3, eps=0.001)))
}

## 4.1 All data set----
table_1_total <- table1(~ Manufacturer +
                          ManufacturerModelName +
                          SliceThickness +
                          KVP +
                          XrayTubeCurrent +
                          ExposureTime +
                          Exposure +
                          SpiralPitchFactor,
                  data = data,
                  # extra.col = list("P value"=pvalue),
                  overall = ,
                  render = rndr)
table_1_total

