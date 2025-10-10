rm(list = ls())
library(swfscMisc)
load('../Data/morph.rdata')

adult <- adult |> 
  filter(pttl %in% c("WATL", "EATL", "MEDI", "WPAC", "EPAC")) |> 
  mutate(sexx = factor(sexx)) |> 
  droplevels() |> 
  as.data.frame()
rownames(adult) <- adult$spec

measurementGroups <- function(df, vars) {
  mat <- apply(df[, vars], 2, function(x) as.numeric(!is.na(x)))
  
  num.measured <- apply(mat, 1, sum)
  measure.group <- as.numeric(reorder(
    apply(mat, 1, paste, collapse = ""), 
    num.measured
  ))

  missing.mat <- mat[!duplicated(measure.group), , drop = FALSE]
  rownames(missing.mat) <- unique(measure.group)
  missing.mat[order(nchar(rownames(missing.mat)), rownames(missing.mat))]
  
  list(
    missing.mat = missing.mat,
    df = data.frame(num.measured = num.measured, measure.group = measure.group)
  )
}

meas.grps <- measurementGroups(adult, cran.meas)

meas.grps$missing.mat |> 
  as.data.frame() |> 
  rownames_to_column("measure.group") |> 
  mutate(measure.group = as.numeric(measure.group)) |> 
  pivot_longer(-measure.group, names_to = "measure", values_to = "not.missing") |> 
  left_join(
    meas.grps$df |> 
      group_by(measure.group) |> 
      summarize(n = n(), .groups = "drop"),
    by = "measure.group"
  ) |> 
  mutate(
    total.n = n * not.missing,
    measure.group = factor(measure.group),
    measure = factor(measure, levels = cran.meas)
  ) |> 
  arrange(measure, measure.group) |> 
  group_by(measure) |> 
  mutate(cum.total = cumsum(total.n)) |> 
  ggplot(aes(measure, measure.group, fill = cum.total)) +
  geom_tile() +
  scale_fill_viridis_c(option = "A") + 
  theme(legend.position = "top")

missing.smry <- table(
  measure.group = meas.grps$df$measure.group, 
  pttl = adult$pttl
) |> 
  as.data.frame() |> 
  group_by(pttl) |> 
  mutate(
    cum.num.measured = sum(Freq) - cumsum(Freq),
    cum.pct.measured = 1 - (cumsum(Freq) / sum(Freq)),
    measure.group = factor(measure.group, levels = rev(levels(measure.group))),
  ) |> 
  ungroup() 

missing.smry |> 
  ggplot() +
  geom_tile(aes(pttl, measure.group, fill = cum.pct.measured)) +
  geom_point(
    aes(pttl, measure.group), 
    color = "white", 
    data = missing.smry |> 
      group_by(pttl) |> 
      summarize(
        measure.group = measure.group[which.min(cum.pct.measured >= 0.75)], 
        .groups = "drop"
      )
  ) +
  scale_fill_viridis_c(option = "A") + 
  theme(legend.position = "top")

cran.vars <- c(cran.meas, tooth.counts)

imdoFunc <- function(df, vars, split.var, group.var) {
  .func <- function(df, vars, group.var) {
    i <- !is.na(df[[group.var]])
    imdo(df[i, vars], df[i, group.var])
  }
  
  c(
    sapply(
      split(df, df[[split.var]]), 
      .func, vars = vars, group.var = group.var,
      simplify = FALSE
    ),
    list(all = .func(df, vars, group.var))
  )
}

sex.imdo <- imdoFunc(adult, cran.vars, "pttl", "sexx")
pop.imdo <- imdoFunc(adult, cran.vars, "sexx", "pttl")

pacific.imdo <- imdoFunc(
  adult |> 
    filter(pttl %in% c("EPAC", "WPAC")) |> 
    droplevels(),
  cran.vars, "sexx", "pttl"
)

atlantic.imdo <- imdoFunc(
  adult |> 
    filter(pttl %in% c("WATL", "EATL", "MEDI")) |> 
    droplevels(),
  cran.vars, "sexx", "pttl"
)

save.image("../Results/morph_missing_data.rdata")
