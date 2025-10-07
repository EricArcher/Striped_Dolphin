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

smryTable <- function(df, morphs, ..., digits = 0) {
  library(tidyverse)
  group_vars <- enquos(...)
  
  total.n <- df %>%
    group_by(!!!group_vars) %>%
    summarize(n = n(), .groups = "drop") %>%
    ungroup
  
  smry <- df %>%
    select(!!!group_vars, all_of(morphs)) %>%
    pivot_longer(all_of(morphs), names_to = "variable", values_to = "value") %>%
    group_by(!!!group_vars, variable) %>%
    summarize(
      n.x = sum(!is.na(value)),
      mean.x = round(mean(value, na.rm = TRUE), digits),
      sd.x = round(sd(value, na.rm = TRUE), digits),
      median.x = round(median(value, na.rm = TRUE), digits),
      min.x = round(min(value, na.rm = TRUE), digits),
      max.x = round(max(value, na.rm = TRUE), digits),
      .groups = "drop"
    ) %>%
    mutate(
      smry = paste0(
        n.x, "\\\n",
        mean.x, " (", sd.x, ")\\\n",
        median.x, " (", min.x, " - ", max.x, ")"
      )
    ) %>%
    select(!!!group_vars, variable, smry) %>%
    spread(variable, smry) %>%
    select(!!!group_vars, all_of(morphs))
  
  left_join(total.n, smry, by = sapply(group_vars, rlang::as_name))
}


plotMissing <- function(df, vars) {
  df[, c("spec", "pttl", vars)] %>%
    pivot_longer(-c(spec, pttl), names_to = "measure", values_to = "value") %>%
    mutate(
      value = ifelse(is.na(value), 0, 1),
      id = reorder(paste(pttl, spec), value),
      measure = reorder(measure, value),
      pttl = factor(ifelse(value == 0, NA, pttl))
    ) %>%
    ggplot(aes(measure, id)) +
    geom_tile(aes(fill = pttl)) +
    scale_fill_brewer(palette = "Set2") +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = -45, hjust = 0)
    )
}


imdoSmry <- function(var.list, df) {
  df.smry <- lapply(var.list, function(vars) {
    var.df <- df[, c("pttl", "sex", vars)] %>%
      filter(complete.cases(.))
    var.df %>%
      mutate(
        sex = ifelse(is.na(sex), "U", sex),
        sex = factor(sex, levels = c("M", "F", "U"))
      ) %>%
      group_by(pttl, sex) %>%
      summarize(n = n(), .groups = "keep") %>%
      ungroup() %>%
      group_by(pttl) %>%
      summarize(
        n = paste0(sum(n), "\n(", paste(n, sex, sep = "", collapse = ":"), ")"),
        .groups = "keep"
      ) %>%
      ungroup() %>%
      pivot_wider(names_from = "pttl", values_from = "n") %>%
      bind_cols(
        n.vars = length(vars),
        vars = paste(vars, collapse = ", ")
      ) %>%
      mutate(n.skulls = nrow(var.df))
  }) %>% 
    bind_rows() %>%
    mutate(iter = 1:n())
  
  p1 <- unlist(df.smry[1, c("n.vars", "n.skulls")])
  p2 <- unlist(df.smry[nrow(df.smry), c("n.vars", "n.skulls")])
  pts <- as.matrix(df.smry[, c("n.vars", "n.skulls")])
  
  cbind(df.smry, swfscMisc::intersectingPoint(pts, p1, p2)) %>%
    mutate(D.opt = distance == max(distance))
}