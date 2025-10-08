rm(list = ls())
library(tidyverse)
library(rfPermute)
load("../Results/morph_missing_data.rdata")

rf.sex <- sapply(sex.imdo, function(x) {
  df <- x$opt.mat
  df$sex <- factor(adult[rownames(df), "sex"])
  rf <- rfPermute(
    sex ~ .,   
    data = df,
    ntree = 50000,
    proximity = TRUE,
    sampsize = balancedSampsize(df$sex),
    nrep = 1,
    num.cores = 8
  )
  list(df = df, rf = rf)
}, simplify = FALSE)

rf.pop <- sapply(pop.imdo, function(x) {
  df <- x$opt.mat
  df$pttl <- factor(adult[rownames(df), "pttl"])
  rf <- rfPermute(
    pttl ~ .,   
    data = df,
    ntree = 50000,
    proximity = TRUE,
    sampsize = balancedSampsize(df$pttl),
    nrep = 1,
    num.cores = 8
  )
  list(df = df, rf = rf)
}, simplify = FALSE)

# rf.pacific <- sapply(pacific.imdo, function(x) {
#   df <- x$opt.mat
#   df$pttl <- factor(adult[rownames(df), "pttl"])
#   rf <- rfPermute(
#     pttl ~ .,   
#     data = df,
#     ntree = 50000,
#     proximity = TRUE,
#     sampsize = balancedSampsize(df$pttl),
#     nrep = 1,
#     num.cores = 8
#   )
#   list(df = df, rf = rf)
# }, simplify = FALSE)
# 
# rf.atlantic <- sapply(atlantic.imdo, function(x) {
#   df <- x$opt.mat
#   df$pttl <- factor(adult[rownames(df), "pttl"])
#   rf <- rfPermute(
#     pttl ~ .,   
#     data = df,
#     ntree = 50000,
#     proximity = TRUE,
#     sampsize = balancedSampsize(df$pttl),
#     nrep = 1,
#     num.cores = 8
#   )
#   list(df = df, rf = rf)
# }, simplify = FALSE)

save.image("../Results/morph_random_forest.rdata")