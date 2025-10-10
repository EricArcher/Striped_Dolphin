rm(list = ls())
library(tidyverse)
library(rfPermute)
load("../Results/morph_missing_data.rdata")

rf.sex <- sapply(sex.imdo, function(x) {
  df <- x$opt.mat
  df$sexx <- factor(adult[rownames(df), "sexx"])
  rf <- rfPermute(
    sexx ~ .,   
    data = df,
    ntree = 150000,
    proximity = TRUE,
    sampsize = balancedSampsize(df$sexx),
    nrep = 1000,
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
    ntree = 400000,
    proximity = TRUE,
    sampsize = balancedSampsize(df$pttl),
    nrep = 1000,
    num.cores = 8
  )
  list(df = df, rf = rf)
}, simplify = FALSE)

rf.pacific <- sapply(pacific.imdo, function(x) {
  df <- x$opt.mat
  df$pttl <- factor(adult[rownames(df), "pttl"])
  rf <- rfPermute(
    pttl ~ .,
    data = df,
    ntree = 10000,
    proximity = TRUE,
    sampsize = balancedSampsize(df$pttl),
    nrep = 1000,
    num.cores = 8
  )
  list(df = df, rf = rf)
}, simplify = FALSE)

rf.atlantic <- sapply(atlantic.imdo, function(x) {
  df <- x$opt.mat
  df$pttl <- factor(adult[rownames(df), "pttl"])
  rf <- rfPermute(
    pttl ~ .,
    data = df,
    ntree = 5000,
    proximity = TRUE,
    sampsize = balancedSampsize(df$pttl),
    nrep = 1000,
    num.cores = 8
  )
  list(df = df, rf = rf)
}, simplify = FALSE)

save(rf.sex, rf.pop, rf.pacific, rf.atlantic, file = "../Results/morph_random_forest.rdata")
