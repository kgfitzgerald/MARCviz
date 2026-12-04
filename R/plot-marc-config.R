# not for export
marc_kinds <- list(
  layer = c("LayerInstance", "Layer"),
  scale = c("ScaleContinuous", "Scale"),
  theme = c("theme", "ggplot2::theme"),
  labels = c("labels", "ggplot2::labels")
)

# not for export
marc_config_spec <- c(
  left_background = "layer",
  right_background = "layer",
  origin_vline = "layer",
  origin_hline = "layer",
  left_label = "layer",
  right_label = "layer",
  scale_x = "scale",
  base_theme = "theme",
  study_point = "layer",
  study_scale_size = "scale",
  study_scale_y = "scale",
  study_labs = "labels",
  study_theme = "theme",
  summary_point = "layer", 
  summary_dist = "layer",
  summary_scale_y = "scale",
  summary_title_label = "layer",
  summary_mean_label = "layer",
  summary_n_label = "layer",
  summary_labs = "labels",
  summary_theme = "theme",
  summary_only_scale_y = "scale",
  summary_only_title_label = "layer",
  summary_only_mean_label = "layer",
  summary_only_n_label = "layer",
  summary_only_labs = "labels",
  summary_only_theme = "theme"
)

# not for export
new_marc_config <- function(x = list()) {
  stopifnot(is.list(x))
  structure(x, class = "marc_config")
}

# in validator, check for MARCviz_marc_config and layers inherit ggplot2 classes
# could also define nice printing with print.MARCviz_marc_config. not for export
validate_marc_config <- function(config, call = rlang::caller_env()) {
  if (!inherits(config, "marc_config")) {
    cli::cli_abort(
      message = "{.arg config} must be a {.cls marc_config}, not 
      {.obj_type_friendly {config}}.",
      call = call
    )
  }
  
  missing <- setdiff(names(marc_config_spec), names(config))
  if (length(missing) > 0) {
    cli::cli_abort(
      message = "{.arg config} is missing {.field {missing}}.",
      call = call
    )
  }
  
  for (field in names(marc_config_spec)) {
    kind <- marc_config_spec[[field]]
    value <- config[[field]]
    
    if (!inherits(value, marc_kinds[[kind]])) {
      cli::cli_abort(
        message = "`{field}` must be a single ggplot2 {kind}, not 
        {.obj_type_friendly {value}}.",
        class = "marcviz_validate_marc_config_class",
        call = call
      )
    }
  }
  
  config
}

marc_config <- function(
    left_background = default_left_background(),
    right_background = default_right_background(),
    origin_vline = default_origin_vline(),
    origin_hline = default_origin_hline(),
    left_label = default_left_label(),
    right_label = default_right_label(),
    scale_x = default_scale_x(),
    base_theme = ggplot2::theme_light(),
    
    # Study plot
    study_point = default_study_point(),
    study_scale_size = default_study_scale_size(),
    study_scale_y = default_study_scale_y(),
    study_labs = default_study_labs(),
    study_theme = default_study_theme(),
    
    # Summary plot
    summary_point = default_summary_point(),
    summary_dist = default_summary_dist(),
    summary_scale_y = default_summary_scale_y(),
    summary_title_label = default_summary_title_label(),
    summary_mean_label = default_summary_mean_label(),
    summary_n_label = default_summary_n_label(),
    summary_labs = default_summary_labs(),
    summary_theme = default_summary_theme(),
    
    # Summary only plot
    summary_only_scale_y = default_summary_only_scale_y(),
    summary_only_title_label = default_summary_only_title_label(),
    summary_only_mean_label = default_summary_only_mean_label(),
    summary_only_n_label = default_summary_only_n_label(),
    summary_only_labs = default_summary_only_labs(),
    summary_only_theme = default_summary_only_theme()
) {
  config <- new_marc_config(mget(names(formals())))
  validate_marc_config(config)
}

# no export, just so that left/right has good caller environments on error
background_rect <- function(
    xmin,
    xmax,
    ymin,
    ymax,
    alpha,
    fill,
    ...,
    call = rlang::caller_env()
) {
  reserved <- intersect(...names(), "geom")
  if (length(reserved) > 0) {
    cli::cli_abort(
      message = c(
        "Can't supply {.arg {reserved}} in {.arg ...}.",
        "i" = "{.arg geom} for {.fn ggplot2::annotate} is set internally."
      ),
      class = "marcviz_background_reserved_arg",
      call = call
    )
  }
  
  ggplot2::annotate(
    geom = "rect",
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax,
    alpha = alpha,
    fill = fill,
    ...
  )
}

#' Default Left and Right Background
#' @rdname default_left_background
#' 
#' @description
#' Both `default_left_background` and `default_right_background` create
#' `rect` geom layers, separated at the origin by default, as a visual indicator 
#' of negative and positive effect size values, respectively. They are wrappers 
#' around [`annotate()`][ggplot2::annotate] and passed to [`marc_config`] by 
#' default.
#' 
#' @param xmin,xmax The horizontal position of the layer. For the left layer, 
#'   `xmin` defaults to `-Inf` and `xmax` defaults to `0`. For the right layer, 
#'   `xmin` defaults to `0` and `xmax` defaults to `Inf`.
#' @param ymin,ymax The vertical position of the layer. Defaults to `-Inf` and 
#'   `Inf`, respectively, to cover the entire vertical space.
#' @param alpha A value between 0 and 1 representing the opacity of the 
#'   background. Lower values correspond to more transparent backgrounds. 
#'   Defaults to `0.1`.
#' @param fill Color to fill the layer. Note that the `base_theme` argument 
#'   in `marc_config` may alter the fill colors. Defaults to `"red"` for the 
#'   left layer and `"blue"` for the right layer.
#' @param ... Other arguments passed on to `annotate()`.
#'
#' @returns A `rect` geom.
#' 
#' @note 
#' Since the left and right layers are separated at the origin by default, if
#' the `origin_vline` argument in `marc_config` is manually changed to a 
#' intercept other than 0, then the left layer's `xmin` and right layer's `xmax`
#' argument need to match the new intercept to maintain coherent visual 
#' separation.
#' 
#' Additionally, the `geom` argument is unavailable to ensure the output is 
#' always a `rect` geom.
#' 
#' @export
#'
#' @examples
#' # You can customize these layers by using the provided arguments or using 
#' # other valid arguments passed to `annotate()` via `...`
#' custom_config <- marc_config(
#'   left_background = default_left_background(
#'     fill = "orange",
#'     color = "red"
#'   ),
#'   right_background = default_right_background(
#'     fill = "green",
#'     color = "blue"
#'   )
#' )
#' 
#' # dev: adjust this once adjust mock data
#' plot_marc(viz_MA_data, custom_config)
#' 
#' # If you adjust the `xintercept` argument of `origin_vline`, you can adjust
#' # the left and right layers to match the new intercept
#' reposition_config <- marc_config(
#'   left_background = default_left_background(
#'     xmax = 1,
#'     fill = "orange",
#'     color = "red"
#'   ),
#'   right_background = default_right_background(
#'     xmin = 1,
#'     fill = "green",
#'     color = "blue"
#'   ),
#'   origin_vline = default_origin_vline(
#'     xintercept = 1
#'   )
#' )
#' 
#' # dev: adjust!
#' plot_marc(viz_MA_data, reposition_config)
default_left_background <- function(
    xmin = -Inf,
    xmax = 0,
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.1,
    fill = "red",
    ...
) {
  background_rect(
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax,
    alpha = alpha,
    fill = fill,
    ...
  )
}

#' @rdname default_left_background
#' @export
default_right_background <- function(
    xmin = 0,
    xmax = Inf,
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.1,
    fill = "blue",
    ...
) {
  background_rect(
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax,
    alpha = alpha,
    fill = fill,
    ...
  )
}

default_origin_vline <- function(
    xintercept = 0,
    ...
) {
  ggplot2::geom_vline(
    xintercept = xintercept,
    ...
  )
}

# document that changing xintercept means change left/right label npcy
default_origin_hline <- function(
    yintercept = 0,
    ...
) {
  ggplot2::geom_hline(
    yintercept = yintercept,
    ...
  )
}

# note: in docs, this recommended npcy for 7x5in. adjust as needed
default_left_label <- function(
    label = "Decreasing Scores (SMD < 0)",
    npcx = 0.25,
    npcy = 0.015,
    hjust = "center",
    ...
) {
  reserved <- intersect(...names(), "geom")
  if (length(reserved) > 0) {
    cli::cli_abort(
      message = c(
        "Can't supply {.arg {reserved}} to {.fn default_left_label}.",
        "i" = "{.arg geom} for {.fn ggpp::annotate} is set internally."
      ),
      class = "marcviz_left_label_reserved_arg"
    )
  }
  
  ggpp::annotate(
    geom = "label_npc",
    label = label,
    npcx = npcx,
    npcy = npcy,
    hjust = hjust,
    ...
  )
}

default_right_label <- function(
    label = "Increasing Scores (SMD > 0)",
    npcx = 0.75,
    npcy = 0.015,
    hjust = "center",
    ...
) {
  reserved <- intersect(...names(), "geom")
  if (length(reserved) > 0) {
    cli::cli_abort(
      message = c(
        "Can't supply {.arg {reserved}} to {.fn default_right_label}.",
        "i" = "{.arg geom} for {.fn ggpp::annotate} is set internally."
      ),
      class = "marcviz_right_label_reserved_arg"
    )
  }
  
  ggpp::annotate(
    geom = "label_npc",
    label = label,
    npcx = npcx,
    npcy = npcy,
    hjust = hjust,
    ...
  )
}

# if user sets such that cuts off data, might have to set custom warning on
# why; especially if `summary_only` but study_plot has data cut off, and 
# `summary_data` does not, AND/OR, say those data points are still in the
# calculation of summary_d and summary_se
default_scale_x <- function(
    limits = \(x) c(-max(abs(x)), max(abs(x))),
    breaks = scales::breaks_extended(n = 10),
    expand = ggplot2::expansion(mult = c(0.15, 0.15)),
    ...
) {
  ggplot2::scale_x_continuous(
    limits = limits,
    breaks = breaks,
    expand = expand,
    ...
  )
}

default_study_point <- function(
    color = "navyblue",
    alpha = 0.5,
    ...
) {
  ggplot2::geom_point(
    color = color,
    alpha = alpha,
    ...
  )
}

default_study_scale_size <- function(
    name = "Weight",
    max_size = 10,
    guide = ggplot2::guide_legend(reverse = TRUE),
    ...
) {
  ggplot2::scale_size_area(
    name = name,
    max_size = max_size,
    guide = guide,
    ...
  )
}

# note: in docs mention this is recommended for 7x5in plot
default_study_scale_y <- function(
    limits = \(y) c(0, max(abs(y))),
    breaks = scales::breaks_extended(n = 6),
    expand = ggplot2::expansion(mult = c(0.15, 0.15)),
    ...
) {
  ggplot2::scale_y_continuous(
    limits = limits,
    breaks = breaks,
    expand = expand,
    ...
  )
}

default_study_labs <- function(
    x = "Standardized Mean Difference (SMD)",
    y = "Weight",
    ...
) {
  ggplot2::labs(
    x = x,
    y = y,
    ...
  )
}

default_study_theme <- function(
    legend.position = "none",
    panel.grid.minor.y = ggplot2::element_blank(),
    axis.title = ggplot2::element_text(size = 12, color = "black"),
    axis.ticks.y = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(size = 12, color = "black"),
    axis.text.y = ggplot2::element_text(size = 12, color = "black"),
    ...
) {
  ggplot2::theme(
    legend.position = legend.position,
    panel.grid.minor.y = panel.grid.minor.y,
    axis.title = axis.title,
    axis.ticks.y = axis.ticks.y,
    axis.text.x = axis.text.x,
    axis.text.y = axis.text.y,
    ...
  )
}

default_summary_point <- function(
    color = "navyblue",
    size = 5,
    ...
) {
  ggplot2::geom_point(
    color = color,
    size = size,
    ...
  )
}

# weird call for `size` with invalid args, compare to normal call to stat_dots.
# no custom functionality in og code, so investigate how changing params breaks
# new code
default_summary_dist <- function(
    side = "both",
    size = 1,
    ...
) {
  reserved <- intersect(...names(), c("mapping", "data"))
  if (length(reserved) > 0) {
    cli::cli_abort(
      message = c(
        "Can't supply {.arg {reserved}} to {.fn default_summary_dist}.",
        "i" = "{.arg mapping} and {.arg data} for {.fn ggdist::stat_dots} 
        are set internally.",
        "i" = "To draw a different layer, pass it to {.arg summary_dist} in 
        {.fn marc_config}."
      ),
      class = "marcviz_summary_dist_reserved_arg"
    )
  }
  
  ggdist::stat_dots(
    mapping = ggplot2::aes(
      xdist = .data$summary_dist,
      x = NULL,
      y = 0
    ),
    side = side,
    size = size,
    ...
  )
}

default_summary_title_label <- function(
    label = "SUMMARY OF THE EVIDENCE",
    npcx = 0.006,
    npcy = 0.98,
    size = 12 / ggplot2::.pt,
    ...
) {
  ggpp::geom_label_npc(
    label = label,
    npcx = npcx,
    npcy = npcy,
    size = size,
    ...
  )
}

# write in docs can write own label using label arg, but digits/prefix useless
default_summary_mean_label <- function(
    prefix = "Mean SMD:",
    digits = 2,
    npcx = 0.994,
    npcy = 0.98,
    size = 12 / ggplot2::.pt,
    ...
) {
  reserved <- intersect(...names(), c("mapping", "data", "inherit.aes"))
  if (length(reserved) > 0) {
    cli::cli_abort(
      message = c(
        "Can't supply {.arg {reserved}} to {.fn default_summary_mean_label}.",
        "i" = "{.arg mapping}, {.arg data}, and {.arg inherit.aes} for 
        {.fn ggpp::geom_label_npc} are set internally.",
        "i" = "To write your own label, use {.arg label}."
      ),
      class = "marcviz_summary_mean_label_reserved_arg"
    )
  }
  
  ggpp::geom_label_npc(
    mapping = ggplot2::aes(
      label = glue::glue("{prefix} {round(.data$summary_d, digits)}")
    ),
    npcx = npcx,
    npcy = npcy,
    size = size,
    inherit.aes = FALSE,
    ...
  )
}

default_summary_n_label <- function(
    prefix = "# Studies:",
    digits = 2,
    npcx = 0.994,
    npcy = 0.84,
    size = 12 / ggplot2::.pt,
    ...
) {
  reserved <- intersect(...names(), c("mapping", "data", "inherit.aes"))
  if (length(reserved) > 0) {
    cli::cli_abort(
      message = c(
        "Can't supply {.arg {reserved}} to {.fn default_summary_n_label}.",
        "i" = "{.arg mapping}, {.arg data}, and {.arg inherit.aes} for 
        {.fn ggpp::geom_label_npc} are set internally.",
        "i" = "To write your own label, use {.arg label}."
      ),
      class = "marcviz_summary_n_label_reserved_arg"
    )
  }
  
  ggpp::geom_label_npc(
    mapping = ggplot2::aes(
      label = glue::glue("{prefix} {round(.data$n, digits)}")
    ),
    npcx = npcx,
    npcy = npcy,
    size = size,
    inherit.aes = FALSE,
    ...
  )
}

# explain docs how this is used, and suggest do not mess with limits
default_summary_scale_y <- function(
    expand = ggplot2::expansion(mult = c(0.65, 0.65)),
    ...
) {
  ggplot2::scale_y_continuous(
    expand = expand,
    ...
  )
}

# note: when document, make sure to let users know that if want to set these
# also have to remove axis.title = blank in default_summary_theme
default_summary_labs <- function(
    x = "",
    y = "",
    ...
) {
  ggplot2::labs(
    x = x,
    y = y,
    ...
  )
}

# note: in docs mention this overrides some of base_theme and summary_only
# inherits these options
default_summary_theme <- function(
    panel.grid.major = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    axis.title = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank(),
    axis.text = ggplot2::element_blank(),
    ...
) {
  ggplot2::theme(
    panel.grid.major = panel.grid.major,
    panel.grid.minor = panel.grid.minor,
    axis.title = axis.title,
    axis.ticks = axis.ticks,
    axis.text = axis.text,
    ...
  )
}

default_summary_only_title_label <- function(
    npcx = 0.009,
    npcy = 0.985,
    ...
) {
  default_summary_title_label(
    npcx = npcx,
    npcy = npcy,
    ...
  )
}

default_summary_only_mean_label <- function(
    npcx = 0.991,
    npcy = 0.985,
    ...
) {
  default_summary_mean_label(
    npcx = npcx,
    npcy = npcy,
    ...
  )
}

default_summary_only_n_label <- function(
    npcx = 0.991,
    npcy = 0.915,
    ...
) {
  default_summary_n_label(
    npcx = npcx,
    npcy = npcy,
    ...
  )
}

default_summary_only_scale_y <- function(
    expand = ggplot2::expansion(mult = c(0.4, 0.4)),
    ...
) {
  default_summary_scale_y(
    expand = expand,
    ...
  )
}

default_summary_only_labs <- function(
    x = "Standardized Mean Difference (SMD)",
    ...
) {
  default_summary_labs(
    x = x,
    ...
  )
}

default_summary_only_theme <- function(
    plot.title = ggplot2::element_text(size = 16, color = "black"),
    axis.title.x = ggplot2::element_text(size = 12, color = "black"),
    axis.text.x = ggplot2::element_text(size = 12, color = "black"),
    ...
) {
  default_summary_theme(
    plot.title = plot.title,
    axis.title.x = axis.title.x,
    axis.text.x = axis.text.x,
    ...
  )
}