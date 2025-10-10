rm(list = ls())
load('../Data/morph.rdata')

sex.dimorph <- function(pop, vars, df) {
  sapply(vars, function(x) {
    if(is.null(pop)) pop <- unique(df$pttl)
    m <- df |> 
      filter(sexx == "M" & pttl %in% pop) |> 
      pull(x) |> 
      na.omit()
    f <- df |> 
      filter(sexx == "F" & pttl %in% pop) |> 
      pull(x) |> 
      na.omit()
    if(length(f) <= 3 | length(m) <= 3) return(NULL)
    data.frame(
      measure = x, 
      pop = if(length(pop) > 1) "all" else pop,
      n.m = length(m), n.f = length(f), 
      median.m = median(m), median.f = median(f), 
      median.diff = median(m) - median(f), 
      p.value = ks.test(m, f, simulate.p.value = TRUE, B = 2000)$p.value
    )
  }, simplify = FALSE) |> 
    bind_rows()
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
) |> 
  bind_rows() |> 
  mutate(measure = factor(measure, levels = all.meas)) |> 
  select(pop, measure, everything()) |> 
  arrange(pop, measure) |> 
  remove_rownames() |> 
  group_by(pop) |> 
  mutate(
    holm = p.adjust(p.value, method = 'holm'),
    hochberg = p.adjust(p.value, method = 'hochberg'),
    hommel = p.adjust(p.value, method = 'hommel'),
    BH = p.adjust(p.value, method = 'BH'),
    BY = p.adjust(p.value, method = 'BY')
  )

pop.diff <- function(pops, df, vars) {
  sapply(vars, function(x) {
    pop1 <- df |> 
      filter(pttl == pops[1]) |> 
      pull(x) |> 
      na.omit()
    pop2 <- df |> 
      filter(pttl == pops[2]) |> 
      pull(x) |> 
      na.omit()
    if(length(pop1) <= 3 | length(pop2) <= 3) return(NULL)
    data.frame(
      measure = x, 
      pop.1 = pops[1], pop.2 = pops[2],
      n.1 = length(pop1), n.2 = length(pop2), 
      median.1 = median(pop1), median.2 = median(pop2),
      median.diff = median(pop1) - median(pop2), 
      p.value = ks.test(pop1, pop2, simulate.p.value = TRUE, B = 2000)$p.value
    )
  }, simplify = FALSE) |> 
    bind_rows()
}

by.pop <- do.call(rbind, combn(
  unique(as.character(adult$pttl)), 2, 
  pop.diff, df = adult, vars = all.meas, 
  simplify = FALSE
)) |> 
  mutate(sexx = "all") |>
  bind_rows(
    do.call(rbind, combn(
      unique(as.character(adult$pttl)), 2, 
      pop.diff, df = filter(adult, sexx == "M"), vars = all.meas, 
      simplify = FALSE
    )) |> 
      mutate(sexx = "m")
  ) |> 
  bind_rows(
    do.call(rbind, combn(
      unique(as.character(adult$pttl)), 2, 
      pop.diff, df = filter(adult, sexx == "F"), vars = all.meas, 
      simplify = FALSE
    )) |> 
      mutate(sexx = "f")
  ) |> 
  select(pop.1, pop.2, measure, sexx, everything()) |> 
  mutate(measure = factor(measure, levels = all.meas)) |> 
  arrange(pop.1, pop.2, measure, sexx) |> 
  remove_rownames() |> 
  group_by(pop.1, pop.2) |> 
  mutate(
    holm = p.adjust(p.value, method = 'holm'),
    hochberg = p.adjust(p.value, method = 'hochberg'),
    hommel = p.adjust(p.value, method = 'hommel'),
    BH = p.adjust(p.value, method = 'BH'),
    BY = p.adjust(p.value, method = 'BY')
  )

save(by.sex, by.pop, file = "../Results/morph_univariate_ks_tests.rdata")
