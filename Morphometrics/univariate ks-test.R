rm(list = ls())
source("load_data.R")

all.meas <- c(cran.meas, tooth.counts, post.cran.meas, post.cran.counts)

sex.dimorph <- function(pop, vars, df) {
  smry <- lapply(vars, function(x) {
    if(is.null(pop)) pop <- unique(df$pttl)
    m <- df %>% 
      filter(sex == "M" & pttl %in% pop) %>% 
      pull(x) %>% 
      na.omit()
    f <- df %>% 
      filter(sex == "F" & pttl %in% pop) %>% 
      pull(x) %>% 
      na.omit()
    if(length(f) <= 3 | length(m) <= 3) return(NULL)
    data.frame(
      measure = x, 
      pop = if(length(pop) > 1) "all" else pop,
      n.m = length(m), n.f = length(f), 
      median.m = median(m), median.f = median(f), 
      median.diff = median(m) - median(f), 
      p.value = ks.test(m, f)$p.value
    )
  })
  names(smry) <- vars
  do.call(rbind, smry)
}

by.sex <- c(
  list(all = sex.dimorph(NULL, all.meas, adult)),
  sapply(
    unique(as.character(adult$pttl)), 
    sex.dimorph, 
    vars = all.meas, 
    df = adult,
    simplify = FALSE
  )
) %>% 
  bind_rows() %>% 
  mutate(
    measure = factor(measure, levels = all.meas),
    sig = ifelse(p.value <= 0.05, "*", "")
  ) %>% 
  select(pop, measure, everything()) %>% 
  arrange(pop, measure) %>% 
  remove_rownames() 


pop.diff <- function(pops, df, vars) {
  smry <- lapply(vars, function(x) {
    pop1 <- df %>% 
      filter(pttl %in% pops[1]) %>% 
      pull(x) %>% 
      na.omit()
    pop2 <- df %>% 
      filter(pttl %in% pops[2]) %>% 
      pull(x) %>% 
      na.omit()
    if(length(pop1) <= 3 | length(pop2) <= 3) return(NULL)
    data.frame(
      measure = x, 
      pop.1 = pops[1], pop.2 = pops[2],
      n.1 = length(pop1), n.2 = length(pop2), 
      median.1 = median(pop1), median.2 = median(pop2),
      median.diff = median(pop1) - median(pop2), 
      p.value = ks.test(pop1, pop2)$p.value
    )
  })
  names(smry) <- vars
  do.call(rbind, smry)
}

by.pop <- do.call(rbind, combn(
  unique(as.character(adult$pttl)), 2, 
  pop.diff, df = adult, vars = all.meas, 
  simplify = FALSE
)) %>% 
  mutate(sex = "all") %>%
  bind_rows(
    do.call(rbind, combn(
      unique(as.character(adult$pttl)), 2, 
      pop.diff, df = filter(adult, sex == "M"), vars = all.meas, 
      simplify = FALSE
    )) %>% 
      mutate(sex = "m")
  ) %>% 
  bind_rows(
    do.call(rbind, combn(
      unique(as.character(adult$pttl)), 2, 
      pop.diff, df = filter(adult, sex == "F"), vars = all.meas, 
      simplify = FALSE
    )) %>% 
      mutate(sex = "f")
  ) %>% 
  select(pop.1, pop.2, measure, sex, everything()) %>% 
  mutate(
    measure = factor(measure, levels = all.meas),
    sig = ifelse(p.value <= 0.05, "*", "")
  ) %>% 
  arrange(pop.1, pop.2, measure, sex) %>% 
  remove_rownames()

save(by.sex, by.pop, file = "univariate tests ws.rdata")
