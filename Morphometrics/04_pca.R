rm(list = ls())
library(tidyverse)
load("../Results/morph_missing_data.rdata")

pca.func <- function(x) {
  df <- x$opt.mat
  pca <- prcomp(df, center = TRUE, scale = TRUE)
  df <- df |> 
    rownames_to_column('spec') |> 
    bind_cols(pca$x) |> 
    left_join(adult[, c('spec', 'pttl', 'bttl', 'sexx')], by = 'spec')
  list(df = df, pca = pca)
}

pca.sex <- sapply(sex.imdo, pca.func, simplify = FALSE)
pca.pop <- sapply(pop.imdo, pca.func, simplify = FALSE)
pca.atlantic <- sapply(atlantic.imdo, pca.func, simplify = FALSE)
pca.pacific <- sapply(pacific.imdo, pca.func, simplify = FALSE)

save.image("../Results/morph_pca.rdata")