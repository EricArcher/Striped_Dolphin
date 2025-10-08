library(tidyverse)
load("../Data/morph.rdata")

cran.meas <- c(
  "cbln", "tpxn", "tpin", "pvtx", "rosl", "rsw3", "rswh",
  "pmxh", "rswq", "rswb", "pmxb", "pmxw", "preo", "post", 
  "zygo", "pari", "orbi", "anto", "brnh", "brnl", "fosl", 
  "fosh", "wxtn", "wntn", "upro", "raml", "ramh", "loro", 
  "toow"
)

tooth.counts <- c("uplt", "uprt", "lolt", "lort")

post.cran.meas <- c(
  "wvrt", "fchv", "ffor", "ltrn", "lnur", "lfac", "vrft", 
  "vrlg", "srft", "srlg", "pelv", "vtwd", "atlh", "atlw", 
  "atls", "atlp", "thrh", "thrw", "thrs", "lumh", "lumw", 
  "lums", "lumc", "chvl", "manw", "scph", "scpl", "huml", 
  "humw", "radl", "ulnl"
)

post.cran.counts <- c(
  "vrib", "srib", "vert", "thor", "lumb", "caud", "lmcd", 
  "cfus", "ffus", "lfus", "carp", "dig1", "dig2", "dig3", 
  "dig4", "dig5"
)

pttl.levels <- c(
  "WATL", "EATL", "MEDI", "SATL", "WIND", "EIND", "WPAC", "EPAC", "SPAC"
)

osto <- osto |> 
  rename_with(tolower) |> 
  mutate(
    sex = toupper(substr(sexx, 1, 1)),
    pttl = factor(pttl, levels = pttl.levels)
  )

adult <- osto |> 
  filter(chia > 1 | cmat > 0) |> 
  droplevels()

coll.info <- readRDS('../Data/collection_info.rds')
