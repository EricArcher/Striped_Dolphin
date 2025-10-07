library(tidyverse)

load("morph.RData")
source("misc_funcs.R")

osto <- osto %>% 
  setNames(tolower(colnames(.))) %>% 
  mutate(
    sex = toupper(substr(sexx, 1, 1)),
    pttl = factor(pttl, levels = pttl.levels)
  )

adult <- filter(osto, chia > 1) %>% 
  droplevels()