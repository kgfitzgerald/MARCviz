# TODO:
# -add back "More Certain/Less Certain" and dot annotation
# -add back summary explanation with dynamic CI bounds
# -put warning font size on explanation annotation.
# -lintr
# -We should determine a definitive "publication-ready" size (e.g. 5x7 inches)
#  and write about scaling up or down using:
#  https://tidyverse.org/blog/2020/08/taking-control-of-plot-scaling/
#  and how you could scale to other aspect ratio
# - is there value in letting people just print out study plot? maybe so if they
#   want to have the two pieces in a different orientation they don't have to
#   screenshot the study plot, but instead export study and summary and combine?
#   if we do, scale_x calculations should be in if statements with plot creation

plot_marc <- function(
    x,
    ...,
    type = c("full", "summary"),
    config = marc_config()
) {
  type <- rlang::arg_match(type)
  
  # Validate `marc_config` again in case user changes it  after creation
  validate_marc_config(config)
  
  meta_df <- get_meta(x, ..., call = rlang::current_env())
  
  study_plot <- meta_df |>
    ggplot2::ggplot(ggplot2::aes(
      x = .data$d_j,
      y = .data$w_j_percent,
      size = .data$w_j_percent
    )) +
    config$background_left +
    config$background_right +
    config$origin_vline +
    config$origin_hline +
    config$scale_x +
    config$label_left +
    config$label_right +
    config$study_point +
    config$study_scale_size +
    config$study_scale_y +
    config$study_labs +
    config$base_theme +
    config$study_theme
  
  summary_df <- meta_df |> 
    
    # Add `n` for passing value into annotation layer
    dplyr::mutate(n = dplyr::n()) |>
    dplyr::distinct(.data$summary_d, .data$summary_se, .data$n) |>
    dplyr::mutate(
      summary_dist = distributional::dist_normal(
        mu = .data$summary_d,
        sigma = .data$summary_se
      )
    )
  
  # Create a dummy copy of `summary_plot` purely for retrieving x-limits
  dummy_summary <- build_summary_plot(data = summary_df, config = config)
  
  # To ensure unified x-axes between `study_plot` and `summary_plot`, determine
  # the widest interval between both plots. Users can still pass custom x-limits 
  # via `config$scale_x` which could cut off data
  xlim <- range(get_xlim(study_plot), get_xlim(dummy_summary))
  x_coord <- ggplot2::coord_cartesian(xlim = xlim)
  
  if (type == "full") {
    summary_plot <- build_summary_plot(
      data = summary_df,
      config = config,
      annotations = list(
        config$summary_title_label,
        config$summary_mean_label,
        config$summary_n_label
      )
    ) +
      x_coord +
      config$summary_scale_y +
      config$summary_labs +
      config$base_theme +
      config$summary_theme
    
    plot <- cowplot::plot_grid(
      summary_plot,
      study_plot + x_coord,
      ncol = 1,
      align = "v",
      axis = "lr",
      rel_heights = c(0.4, 0.6)
    )
  } else {
    plot <- build_summary_plot(
      data = summary_df,
      config = config,
      annotations = list(
        config$label_left,
        config$label_right,
        config$summary_only_title_label,
        config$summary_only_mean_label,
        config$summary_only_n_label
      )
    ) +
      x_coord +
      config$summary_only_scale_y +
      config$summary_only_labs +
      config$base_theme +
      config$summary_only_theme
  }
  
  return(plot)
}

get_meta <- function(x, ...) {
  UseMethod("get_meta")
}

get_meta.default <- function(x, ..., call = rlang::caller_env()) {
  cli::cli_abort(
    message = "{.arg x} must be one of {.cls rma} object or a data frame, 
    not {.obj_type_friendly {x}}.",
    class = "marcviz_x_not_inherit",
    call = call
  )
}

get_meta.data.frame <- function(
    x,
    d_j,
    se_j,
    method = c("FE", "REML"),
    ...,
    call = rlang::caller_env()
) {
  rlang::check_dots_used(call = call)
  
  if (missing(d_j)) {
    cli::cli_abort(
      message = c(
        "{.arg d_j} must be supplied when {.arg x} is a data frame.",
        "i" = "Use {.arg d_j} to name the column of {.arg x} with effect sizes."
      ),
      class = "marcviz_d_j_missing",
      call = call
    )
  }
  
  if (missing(se_j)) {
    cli::cli_abort(
      message = c(
        "{.arg se_j} must be supplied when {.arg x} is a data frame.",
        "i" = "Use {.arg se_j} to name the column of {.arg x} with standard 
        errors."
      ),
      class = "marcviz_se_j_missing",
      call = call
    )
  }
  
  rlang::arg_match(method, error_call = call)
  
  d_j_name <- rlang::as_label(rlang::enquo(d_j))
  d_j <- dplyr::pull(x, {{ d_j }})
  
  se_j_name <- rlang::as_label(rlang::enquo(se_j))
  se_j <- dplyr::pull(x, {{ se_j }})
  
  if (!is.numeric(d_j)) {
    cli::cli_abort(
      message = "Column {.var {d_j_name}} supplied to {.arg d_j} must be 
      {.cls numeric}, not {.obj_type_friendly {d_j}}.",
      class = "marcviz_d_j_not_numeric",
      call = call
    )
  }
  
  if (!is.numeric(se_j)) {
    cli::cli_abort(
      message = "Column {.var {se_j_name}} supplied to {.arg se_j} must be 
      {.cls numeric}, not {.obj_type_friendly {se_j}}.",
      class = "marcviz_se_j_not_numeric",
      call = call
    )
  }
  
  d_j_na <- which(is.na(d_j))
  if (length(d_j_na) > 0) {
    cli::cli_abort(
      message = c(
        "Column {.var {d_j_name}} supplied to {.arg d_j} must not contain 
        missing values.",
        "x" = "Found missing values in {cli::qty(length(d_j_na))}row{?s} 
        {d_j_na}."
      ),
      class = "marcviz_d_j_na",
      call = call
    )
  }
  
  se_j_na <- which(is.na(se_j))
  if (length(se_j_na) > 0) {
    cli::cli_abort(
      message = c(
        "Column {.var {se_j_name}} supplied to {.arg se_j} must not contain 
        missing values.",
        "x" = "Found missing values in {cli::qty(length(se_j_na))}row{?s} 
        {se_j_na}."
      ),
      class = "marcviz_se_j_na",
      call = call
    )
  }
  
  se_j_not_pos <- which(se_j <= 0)
  if (length(se_j_not_pos) > 0) {
    cli::cli_abort(
      message = c(
        "Column {.var {se_j_name}} supplied to {.arg se_j} must only contain 
        positive values.",
        "x" = "Found zero or negative values in 
        {cli::qty(length(se_j_not_pos))}row{?s} {se_j_not_pos}."
      ),
      class = "marcviz_se_j_not_positive",
      call = call
    )
  }
  
  model <- metafor::rma.uni(
    yi = d_j,
    sei = se_j,
    method = method
  )
  
  # save study labels for after meeting. if we restrict to rma.uni
  # do we need to worry about them for data.frame method? maybe have
  # to require them/figure out a way for rma method
  x |>
    dplyr::as_tibble() |>
    dplyr::mutate(
      w_j = stats::weights(.env$model),
      w_j_percent = w_j / sum(.data$w_j),
      summary_d = as.numeric(.env$model$b),
      summary_se = as.numeric(.env$model$se)
    )
}

get_meta.rma <- function(x, ..., call = rlang::caller_env()) {
  rlang::check_dots_used(call = call)
  
  # Q: what extra checks should be made?
  # Q: how should we handle study labels? if ppl supply rma, will they
  # always have a study label through `slab`? what about data.frame method?
  
  tibble::tibble(
    # study = x$slab,
    d_j = x$yi,
    w_j = stats::weights(x),
    w_j_percent = w_j / sum(w_j),
    summary_d = as.numeric(x$b),
    summary_se = as.numeric(x$se)
  )
}

# get x axis limits for a plot
get_xlim <- function(plot) {
  
  # Suppress to avoid double calling ggplot2's "values outside the scale range"
  # warning if a manual input to `config$scale_x` cuts data off, since 
  # `plot_marc` will warn on both `study_plot` and `summary_plot` draw
  x_scale <- suppressWarnings(ggplot2::get_panel_scales(plot)$x)
  x_scale$get_transformation()$inverse(x_scale$get_limits())
}

build_summary_plot <- function(data, config, annotations = list()) {
  ggplot2::ggplot(data, ggplot2::aes(x = .data$summary_d, y = 0)) +
    config$background_left +
    config$background_right +
    config$origin_vline +
    annotations +
    config$scale_x +
    config$summary_dist +
    config$summary_point
}

# testing ----------------------------------------------------------------------
library(metafor)
library(dplyr)

dat <- escalc(
  measure = "RR",
  ai = tpos,
  bi = tneg,
  ci = cpos,
  di = cneg,
  data = dat.bcg,
  slab = paste(author, year, sep = ", ")
)
res <- rma(yi, vi, data = dat, test = "knha")

data(viz_MA_data)
test_df <- data.frame(
  d_j = viz_MA_data |> filter(k == 100) |> pull(d_j),
  se_j = viz_MA_data |> filter(k == 100) |> pull(se_j)
)

# viz_MARC(res)
plot_marc(res)
plot_marc(test_df, d_j, se_j)
plot_marc(test_df, d_j, se_j, type = "summary")

# testing with small n to see width of stat_plot
plot_marc(test_df |> slice_sample(n = 5), d_j, se_j)
plot_marc(test_df |> slice_sample(n = 10), d_j, se_j)
plot_marc(test_df |> mutate(d_j = -d_j) |> slice_sample(n = 10), d_j, se_j)

# viz_MARC(test_df$d_j, test_df$se_j)
# viz_MARC(test_df$d_j, test_df$se_j, summary_only = TRUE)
