rm(list = ls())
library(tidyverse)

cran.meas <- c(
  "cbln", "tpxn", "tpin", "pvtx", "rosl", "rsw3", "rswh",
  "pmxh", "rswq", "rswb", "pmxb", "pmxw", "preo", "post", 
  "zygo", "pari", "orbi", "anto", "brnh", "brnl", "fosl", 
  "fosh", "wxtn", "wntn", "upro", "raml", "ramh", "loro", 
  "toow"
)

tooth.counts <- c("uplt", "uprt", "lolt", "lort")

post.meas <- c(
  "wvrt", "fchv", "ffor", "ltrn", "lnur", "lfac", "vrft", 
  "vrlg", "srft", "srlg", "pelv", "vtwd", "atlh", "atlw", 
  "atls", "atlp", "thrh", "thrw", "thrs", "lumh", "lumw", 
  "lums", "lumc", "chvl", "manw", "scph", "scpl", "huml", 
  "humw", "radl", "ulnl"
)

post.counts <- c(
  "vrib", "srib", "vert", "thor", "lumb", "caud", "lmcd", 
  "cfus", "ffus", "lfus", "carp", "dig1", "dig2", "dig3", 
  "dig4", "dig5"
)

all.meas <- c(cran.meas, tooth.counts, post.meas, post.counts)

pttl.levels <- c(
  "WATL", "EATL", "MEDI", "SATL", "WIND", "EIND", "WPAC", "EPAC", "SPAC"
)

pttl.colors <- c(
  WATL = '#a6cee3',
  EATL = '#1f78b4',
  MEDI = '#fb9a99',
  WPAC = '#b2df8a',
  EPAC = '#33a02c'
)

sexx.colors <- c(M = '#5e3c99', F = '#e66101')

coll.info <- readxl::read_xlsx('../Data/scoe morphs.xlsx', 'Original Data') |> 
  select(
    SPEC, MUSE, MNUM, COLL, CNUM, DATE, LATT, LONG, POPU, BASN, PTTL, BTTL, LOCA
  ) |> 
  rename_with(tolower) |> 
  mutate(across(everything(), function(x) ifelse(x == '?', NA, x)))

osto <- readxl::read_xlsx('../Data/scoe morphs.xlsx', 'Cleaned Data') |> 
  rename_with(tolower) |> 
  mutate(
    across(
      all_of(c('leng', 'wght', 'cmat', 'chia', all.meas)),
      as.numeric
    ),
    sexx = factor(names(sexx.colors)[sexx], levels = names(sexx.colors)),
    pttl = factor(pttl, levels = pttl.levels),
    toow = toow / 10,
    spec = as.character(spec)
  ) |> 
  droplevels()

adult <- osto |> 
  filter(chia > 1 | cmat > 0) |> 
  droplevels() |> 
  as.data.frame()
rownames(adult) <- adult$spec

save.image('../Data/morph.rdata')