#required packages
library(reshape2)
library(data.table)
library(tidyverse)

formatMaxQuant <- function(filepath) {
  
  p <- as.data.frame(fread(filepath, check.names = FALSE))

  p <- p[,grep(pattern = "Majority protein IDs|Reporter intensity corrected", x = colnames(p))]

  #find no. of samples
  numSamples <- length(grep(pattern = "Reporter intensity corrected [0-9]+$", x = colnames(p)))

  #remove columns with summed intensity
  p <- p[,-c(2:(numSamples+1))]

  #convert to long format
  p <- reshape2::melt(p, value.name = "Intensity")

  #include information on sample
  p$Sample <- unlist(lapply(as.character(p$variable), function(x) strsplit(x, split = " ")[[1]][4]))

  #include information on fraction
  p$Fraction <- (unlist(lapply(as.character(p$variable), function(x) strsplit(x, split = " ")[[1]][5])))

  # keep fraction number only
  p$Fraction <- as.numeric(gsub(pattern = "[[:alpha:]]", replacement = "", x = p$Fraction))

  #change column names of table
  colnames(p)[1] <- c("Protein")

  #remove unnecessary column
  p <- p[,-2]

  #remove contaminants and reverse decoys
  p <- p[!grepl("^CON_|^REV_", p$Protein), ]

  return(p)
}

