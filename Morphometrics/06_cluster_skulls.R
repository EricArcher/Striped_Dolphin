rm(list = ls())
library(tidyverse)
library(densityClust)
load("../Results/morph_missing_data.rdata")

df <- pop.imdo$all$opt.mat
pop.dist <- dist(df)
pop.cl <- densityClust(pop.dist, gaussian = TRUE)
pop.cl <- findClusters(pop.cl)
plotDensityClust(pop.cl)

pop.cl.df <- df |> 
  mutate(cluster = pop.cl$clusters) |> 
  bind_cols(adult[rownames(df), c('pttl', 'sexx')])

table(
  pop.cl.df$pttl, 
  pop.cl.df$sexx, 
  pop.cl.df$cluster, 
  useNA = 'ifany'
) |> 
  prop.table()

save.image('../Results/morph_clusters.rdata')
