smryTable <- function(df, morphs, ..., digits = 0) {
  library(tidyverse)
  group_vars <- enquos(...)
  
  total.n <- df |>
    group_by(!!!group_vars) |>
    summarize(n = n(), .groups = "drop") |>
    ungroup()
  
  smry <- df |>
    select(!!!group_vars, all_of(morphs)) |>
    pivot_longer(all_of(morphs), names_to = "variable", values_to = "value") |>
    group_by(!!!group_vars, variable) |>
    summarize(
      n.x = sum(!is.na(value)),
      mean.x = round(mean(value, na.rm = TRUE), digits),
      sd.x = round(sd(value, na.rm = TRUE), digits),
      median.x = round(median(value, na.rm = TRUE), digits),
      min.x = round(min(value, na.rm = TRUE), digits),
      max.x = round(max(value, na.rm = TRUE), digits),
      .groups = "drop"
    ) |>
    mutate( 
      smry = paste0(
        n.x, "\\\n",
        mean.x, ifelse(n.x == 1, '', paste0(" (", sd.x, ")\\\n")),
        ifelse(n.x == 1, '', paste0(median.x, " (", min.x, " - ", max.x, ")"))
      ),
      smry = ifelse(n.x == 0, '', smry)
    ) |>
    select(!!!group_vars, variable, smry) |>
    spread(variable, smry) |>
    select(!!!group_vars, all_of(morphs))
  
  left_join(total.n, smry, by = sapply(group_vars, rlang::as_name))
}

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

ggBiplot <- function(
  pca, pcs = c(1, 2), mult.fac = 0.8, arrow.size = 1.5, label.size = 6, 
  plot = FALSE
) {
  
  if(is.numeric(pcs)) {
    pcs <- switch(
      class(pca), 
      prcomp = colnames(pca$x)[pcs],
      princomp = colnames(pca$scores)[pcs]
    )
  }
  
  scores <- switch(
    class(pca),
    prcomp = pca$x,
    princomp = pca$scores 
  ) |> 
    as.data.frame() |> 
    dplyr::select(all_of(pcs)) |> 
    stats::setNames(c('x', 'y'))
  
  loadings <- switch(
    class(pca),
    prcomp = pca$rotation,
    princomp = cbind(pca$loadings)
  ) |> 
    as.data.frame() |> 
    dplyr::select(all_of(pcs)) |> 
    stats::setNames(c('x', 'y')) |> 
    tibble::rownames_to_column('variable')
  
  mult.x <- max(scores$x) - min(scores$x) / diff(range(loadings$x))
  mult.y <- max(scores$y) - min(scores$y) / diff(range(loadings$y))
  
  loadings <- mutate(
    loadings,
    x = x * mult.x,
    y = y * mult.y,
    origin = 0
  )
  
  g <- scores |> 
    ggplot2::ggplot(ggplot2::aes(x = .data$x, y = .data$y)) + 
    ggplot2::geom_hline(yintercept = 0) + 
    ggplot2::geom_vline(xintercept = 0) + 
    ggplot2::geom_point(color = "grey", alpha = 0.7) + 
    ggplot2::geom_point(
      data = loadings,
      color = 'red',
      shape = 8
    ) +
    # ggplot2::geom_segment(
    #   ggplot2::aes(x = .data$origin, xend = .data$x, y = .data$origin, yend = .data$y),
    #   data = loadings,
    #   color = "red",
    #   linewidth = arrow.size,
    #   arrow = ggplot2::arrow()
    # ) +
    ggrepel::geom_label_repel(
      ggplot2::aes(label = .data$variable), 
      data = loadings, 
      color = "red", 
      size = label.size
    ) + 
    ggplot2::labs(x = pcs[1], y = pcs[2])
  
  if(plot) print(g)
  invisible(g)
}
