plotMissing <- function(df, vars) {
  df[, c("spec", "pttl", vars)] |>
    pivot_longer(-c(spec, pttl), names_to = "measure", values_to = "value") |>
    mutate(
      value = ifelse(is.na(value), 0, 1),
      id = reorder(paste(pttl, spec), value),
      measure = reorder(measure, value),
      pttl = factor(ifelse(value == 0, NA, pttl))
    ) |>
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
    var.df <- df[, c("pttl", "sex", vars)] |>
      filter(complete.cases(.))
    var.df |>
      mutate(
        sex = ifelse(is.na(sex), "U", sex),
        sex = factor(sex, levels = c("M", "F", "U"))
      ) |>
      group_by(pttl, sex) |>
      summarize(n = n(), .groups = "keep") |>
      ungroup() |>
      group_by(pttl) |>
      summarize(
        n = paste0(sum(n), "\n(", paste(n, sex, sep = "", collapse = ":"), ")"),
        .groups = "keep"
      ) |>
      ungroup() |>
      pivot_wider(names_from = "pttl", values_from = "n") |>
      bind_cols(
        n.vars = length(vars),
        vars = paste(vars, collapse = ", ")
      ) |>
      mutate(n.skulls = nrow(var.df))
  }) |> 
    bind_rows() |>
    mutate(iter = 1:n())
  
  p1 <- unlist(df.smry[1, c("n.vars", "n.skulls")])
  p2 <- unlist(df.smry[nrow(df.smry), c("n.vars", "n.skulls")])
  pts <- as.matrix(df.smry[, c("n.vars", "n.skulls")])
  
  cbind(df.smry, swfscMisc::intersectingPoint(pts, p1, p2)) |>
    mutate(D.opt = distance == max(distance))
}
