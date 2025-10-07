rm(list = ls())
library(densityClust)
source("load_data.R")

vars <- c(
  "cbln", "rosl", 
  "pmxh", "rswb", "preo", "post", 
  "zygo", "pari", "orbi", "brnh", "fosl", 
  "fosh", "wxtn", "wntn", "upro", "raml", "ramh", "loro"
)

df <- adult[complete.cases(adult[, vars]), ]

cran.dist <- dist(df[, vars])
cran.cl <- densityClust(
  cran.dist,
  dc = quantile(cran.dist, 0.03), 
  gaussian = F
)
cran.cl <- findClusters(cran.cl)
plotDensityClust(cran.cl)

table(df$pttl, df$sex, cran.cl$clusters, useNA = "ifany")