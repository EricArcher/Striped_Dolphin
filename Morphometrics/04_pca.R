rm(list = ls())
library(tidyverse)
load("../Results/morph_missing_data.rdata")

pca.func <- function(x) {
  df <- x$opt.mat
  pca <- prcomp(df, center = TRUE, scale = TRUE)
  df <- bind_cols(df, pca$x)
  df <- bind_cols(df, adult[rownames(df), c('pttl', 'bttl', 'sexx')])
  list(df = df, pca = pca)
}

pca.sex <- sapply(sex.imdo, pca.func, simplify = FALSE)
pca.pop <- sapply(pop.imdo, pca.func, simplify = FALSE)
pca.atlantic <- sapply(atlantic.imdo, pca.func, simplify = FALSE)
pca.pacific <- sapply(pacific.imdo, pca.func, simplify = FALSE)

pca.pop$all$df |> 
  ggplot(aes(PC1, PC2)) +
  geom_point(aes(fill = pttl), alpha = 0.7, size = 3, shape = 21, color = 'white') +
  stat_ellipse(aes(color = pttl), level = 0.95)

save.image("../Results/morph_pca.rdata")