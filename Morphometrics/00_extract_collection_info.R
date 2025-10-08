rm(list = ls())
library(tidyverse)

readxl::read_xlsx('../Data/scoe morphs.xlsx', '1 - Original Data') |> 
  select(
    SPEC, MUSE, MNUM, COLL, CNUM, DATE, LATT, LONG, POPU, BASN, BTTL,
    LOCA, SEXX, LENG, WGHT, AGE, GLGS
  ) |> 
  rename_with(tolower) |> 
  saveRDS('../Data/collection_info.rds')