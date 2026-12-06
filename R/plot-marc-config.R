#' Lookup table defining the valid classes for each type in `marc_config_spec`
#' 
#' @noRd
marc_types <- list(
  layer = c("LayerInstance", "Layer"),
  scale = c("ScaleContinuous", "Scale"),
  theme = c("theme", "ggplot2::theme"),
  labels = c("labels", "ggplot2::labels")
)

#' Lookup table defining the valid arguments and their types for `marc_config()`
#' 
#' @noRd
marc_config_spec <- c(
  background_left = "layer",
  background_right = "layer",
  origin_vline = "layer",
  origin_hline = "layer",
  label_left = "layer",
  label_right = "layer",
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

#' Constructor for `marc_config` object
#' 
#' @details
#' The constructor only checks that the input is a list since `marc_config()`
#' returns a list. The more thorough checking of each argument is done in 
#' `validate_marc_config()`.
#' 
#' @noRd
new_marc_config <- function(x = list()) {
  stopifnot(is.list(x))
  structure(x, class = "marc_config")
}

#' Validator for `marc_config` object
#' 
#' @details
#' The validator checks that:
#' * `config` is a valid `marc_config` object
#' * `config` is not missing any arguments that are in `marc_config_spec`
#' * Every argument in `config` inherits the correct classes, as found in
#'   `marc_config_spec` and `marc_type`. This helps restrict the possible inputs
#'   for each argument to avoid draw errors in `plot_marc()`
#'
#' @noRd
validate_marc_config <- function(config, call = rlang::caller_env()) {
  if (!inherits(config, "marc_config")) {
    cli::cli_abort(
      message = "{.arg config} must be a {.cls marc_config}, not 
      {.obj_type_friendly {config}}.",
      class = "marcviz_validate_marc_config_bad_object",
      call = call
    )
  }
  
  missing <- setdiff(names(marc_config_spec), names(config))
  if (length(missing) > 0) {
    cli::cli_abort(
      message = "{.arg config} is missing {.field {missing}}.",
      class = "marcviz_validate_marc_config_missing_arg",
      call = call
    )
  }
  
  for (field in names(marc_config_spec)) {
    type <- marc_config_spec[[field]]
    value <- config[[field]]
    
    if (!inherits(value, marc_types[[type]])) {
      cli::cli_abort(
        message = "{.arg {field}} must be a single ggplot2 {type}, not 
        {.obj_type_friendly {value}}.",
        class = "marcviz_validate_marc_config_class",
        call = call
      )
    }
  }
  
  config
}

# - in notes, mention which layers to change if using odds ratio or other metric
# - mention broken down by base, study, summary, summary_only
# - explain why need NPC for some elements
# - thought about this, but i think we keep "background_left/right" and 
# "label_left/right" because while people can change it, they really shouldnt be
# altering the MARC plot too much. per the og paper, the x-axis and y-axis being 
# continuous and designed how it is was done purpose. i think using left/right 
# instead of negative/positive will help reinforce this. thoughts?
marc_config <- function(
    background_left = default_background_left(),
    background_right = default_background_right(),
    origin_vline = default_origin_vline(),
    origin_hline = default_origin_hline(),
    label_left = default_label_left(),
    label_right = default_label_right(),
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

#' Helper for `default_background_left` and `default_background_right`
#' 
#' @details
#' Instead of copying the same arguments and error checks between the 
#' `default_background_*` functions, this contains everything in one function. 
#' Additionally, uses `caller_env()` to make it easier to see which function the
#' error originated in.
#' 
#' @noRd
draw_background <- function(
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

#' Add shaded background regions
#' 
#' @rdname default_background
#' @description
#' Both `default_background_left` and `default_background_right` add shaded
#' regions in the background of the study and summary plots as a visual 
#' indicator of negative (left) and positive (right) effect size values, 
#' respectively. They are wrappers around [`annotate()`][ggplot2::annotate] and 
#' passed to [`marc_config()`] by default.
#' 
#' @param xmin,xmax Numeric values specifying the lower and upper horizontal 
#'   bounds of the region. To separate at the origin, `xmin` defaults to `-Inf` 
#'   and `xmax` defaults to `0` for the left region. For the right region, 
#'   `xmin` defaults to `0` and `xmax` defaults to `Inf`.
#' @param ymin,ymax Numeric values specifying the lower and upper vertical 
#'   bounds of the region Defaults to `-Inf` and `Inf`, respectively, to cover 
#'   the entire vertical space.
#' @param alpha A numeric value between `0` and `1` specifying the opacity of
#'   the background region.
#' @param fill A string specifying the fill color of the background region Note 
#'   that the `base_theme` argument in `marc_config` may alter the saturation
#'   of the fill color.
#' @param ... Other named arguments passed on to `annotate()`.
#' 
#' @details 
#' By default, `marc_config()` will draw the left and right regions separated at 
#' the origin (x = 0). However, if the `origin_vline` argument is shifted to an 
#' intercept other than 0, then the left region's `xmax` and right region's 
#' `xmin` argument need to match the new intercept to maintain visual 
#' separation.
#' 
#' Additionally, the `geom` argument is unavailable to ensure the output is 
#' always a rectangle (e.g. `geom = rect`).
#' 
#' @returns A `ggplot2` `Layer` that draws a rectangle.
#' 
#' @export
#'
#' @examples
#' # Customize these regions by using the provided arguments or using other 
#' # valid arguments passed to `annotate()` via `...`
#' custom_config <- marc_config(
#'   background_right = default_background_left(
#'     fill = "orange",
#'     color = "red"
#'   ),
#'   background_right = default_background_right(
#'     fill = "green",
#'     color = "blue"
#'   )
#' )
#' 
#' # dev: adjust this once adjust mock data
#' plot_marc(viz_MA_data, custom_config)
#' 
#' # Adjust the left and right regions to match different `xintercept` values in 
#' # `origin_vline`
#' reposition_config <- marc_config(
#'   background_left = default_left_background(
#'     xmax = 1,
#'     fill = "orange",
#'     color = "red"
#'   ),
#'   background_right = default_right_background(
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
#' plot_marc(viz_MA_data, config = reposition_config)
default_background_left <- function(
    xmin = -Inf,
    xmax = 0,
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.1,
    fill = "red",
    ...
) {
  draw_background(
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax,
    alpha = alpha,
    fill = fill,
    ...
  )
}

#' @rdname default_background
#' @export
default_background_right <- function(
    xmin = 0,
    xmax = Inf,
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.1,
    fill = "blue",
    ...
) {
  draw_background(
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax,
    alpha = alpha,
    fill = fill,
    ...
  )
}

# document that changing xintercept means change left/right label npcx
default_origin_vline <- function(
    xintercept = 0,
    ...
) {
  ggplot2::geom_vline(
    xintercept = xintercept,
    ...
  )
}

# will change distance to labels, really shouldnt be altered
default_origin_hline <- function(
    yintercept = 0,
    ...
) {
  ggplot2::geom_hline(
    yintercept = yintercept,
    ...
  )
}

#' Helper for `default_label_left` and `default_label_right`
#' 
#' @details
#' Instead of copying the same arguments and error checks between the 
#' `default_label_*` functions, this contains everything in one function. 
#' Additionally, uses `caller_env()` to make it easier to see which function the
#' error originated in.
#' 
#' @noRd
draw_label <- function(
    label,
    npcx,
    npcy,
    hjust,
    ...,
    call = rlang::caller_env()
) {
  reserved <- intersect(...names(), "geom")
  if (length(reserved) > 0) {
    cli::cli_abort(
      message = c(
        "Can't supply {.arg {reserved}} in {.arg ...}.",
        "i" = "{.arg geom} for {.fn ggpp::annotate} is set internally."
      ),
      class = "marcviz_label_reserved_arg",
      call = call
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

#' Add effect size magnitude annotations
#' 
#' @rdname default_label
#' 
#' @description
#' Both `default_label_left` and `default_label_right` add labels to the study
#' and summary plots as a visual guide for negative (left) and positive (right) 
#' effect size values. They are wrappers around [`annotate()`][ggpp::annotate()] 
#' from the [`ggpp`] package and passed to [`marc_config()`] by default.
#'
#' @param label A string specifying the text to be displayed in the label.
#' @param npcx A numeric value in NPC specifying the horizontal position of the 
#'   label. See **Note** for more information.
#' @param npcy A numeric value in NPC specifying the vertical position of the 
#'   label.
#' @param hjust Either a string (`"top"`, `"middle"`, `"bottom"`, `"left"`, 
#'   `"center"`, or `"right"`) or a number between `0` and `1` specifying the 
#'   horizontal justification of the label.
#' @param ... Other named arguments passed on to `annotate()`.
#' 
#' @details
#' In combination with the defaults for `scale_x` in `marc_config()`, the 
#' default `npcx` values for these annotations will ensure that they are always 
#' centered horizontally in their respective regions. However, if the `limits` 
#' of `scale_x` are altered to be asymmetric (i.e. either the left or right 
#' region is larger), then these annotations will not be centered horizontally. 
#' This is because they are drawn in NPC and not in units based on the input 
#' data. In this case, adjust the values of `npcx` to shift the annotations to 
#' their proper positions.
#' 
#' Similarly, the defaults for `study_scale_y` in `marc_config()` and the 
#' default `npcy` values for these annotations will provide an even amount of 
#' white space between the x-axis and bottom border of the study plot for the 
#' default 5x7 inch output. Adjusting the `limits` or other arguments of 
#' `scale_y` may cause an uneven amount of white space for similar reasons as 
#' `scale_x` above, requiring adjustments to the values of `npcy`. This is also 
#' the case for `summary_scale_y` and `summary_only_scale_y` in `marc_config`, 
#' however those plots do not have a traditional x-axis line so the issues noted 
#' above are less noticeable.
#' 
#' Additionally, the `label` argument accepts data frames, ggplots, and grobs 
#' as valid inputs as part of the `ggpp` package, but these have not been 
#' thoroughly tested in `MARCviz`.
#' 
#' @returns A `ggplot2` `Layer` that draws a label in normalized parent 
#' coordinates.
#' 
#' @note
#' Normalized parent coordinates (NPC) position child elements relative to their 
#' parent element (e.g. the ggplot) on a 0 to 1 scale. For example, (0, 0) 
#' represents the bottom left corner and (1, 1) represents the top right corner 
#' of the plot. This differs from `ggplot2` functions like 
#' [`annotate`][ggplot2::annotate()] in that the coordinate system is not drawn 
#' in units based on the input data. That means (0, 0) always represents the 
#' bottom left corner of the parent plot, no matter what the input data is.
#' 
#' @seealso For NPC interactions: [`default_scale_x`], 
#' [`default_study_scale_y`], [`default_summary_scale_y`], 
#' [`default_summary_only_scale_y`]
#' 
#' @export
#'
#' @examples
#' # Change the label text for {some other ES metric}
#' # TODO. q: include code for other labels i.e. mean_label?
#' 
#' # Adjust the background colors of the labels
#' label_config <- marc_config(
#'   label_left = default_label_left(fill = "pink")
#'   label_right = default_label_right(fill = "lightblue")
#' )
#' 
#' plot_marc(viz_MA_data, config = label_config)
default_label_left <- function(
    label = "Decreasing Scores (SMD < 0)",
    npcx = 0.25,
    npcy = 0.015,
    hjust = "center",
    ...
) {
  draw_label(
    label = label,
    npcx = npcx,
    npcy = npcy,
    hjust = hjust,
    ...
  )
}

#' @rdname default_label
#' @export
default_label_right <- function(
    label = "Increasing Scores (SMD > 0)",
    npcx = 0.75,
    npcy = 0.015,
    hjust = "center",
    ...
) {
  draw_label(
    label = label,
    npcx = npcx,
    npcy = npcy,
    hjust = hjust,
    ...
  )
}

# observations:
# if user sets such that cuts off data, might have to set custom warning on
# why; especially if `summary_only` but study_plot has data cut off, and 
# `summary_data` does not, AND/OR, say those data points are still in the
# calculation of summary_d and summary_se. test warnings
#
# TODO add anything else about why we want to be symmetric? was there 
# justification in the design?

# add a note like below after deciding where to describe how the plot uses data
# @note
# It is highly recommended to utilize lambda functions for the `limits` 
# argument because `marc_config()` is built without context of the input data.
# See the **Details** section of `marc_config()` for more information.
#

#' Configure a continuous x-axis
#' 
#' @description
#' `default_scale_x` adjusts the continuous x-axis for the study and summary
#' plots. It is a wrapper around 
#' [`scale_x_continuous()`][ggplot2::scale_x_continuous] and passed to 
#' [`marc_config()`] by default.
#'
#' @inheritParams ggplot2::scale_x_continuous limits breaks expand
#' @param ... Other named arguments passed on to `scale_x_continuous()`.
#' 
#' @details
#' Internally, [`plot_marc()`] unifies the x-axis of the study and summary plots
#' by zooming out both plots (via the `xlim` argument of
#' [`coord_cartesian()`][ggplot2::coord_cartesian]) to the widest limits found 
#' in either plot. In most cases, there will be a negligible difference between 
#' the `limits` and `expand` arguments set in `scale_x` and the limits seen in 
#' the output. However, there can be a substantial difference when the rain 
#' cloud visualization in the summary plot is wider than the scatterplot in the 
#' study plot.
#' 
#' It is recommended to maintain the symmetry across the y-axis in the `limits`
#' and `expand` arguments of this function because this is assumed for the 
#' default positioning of the label arguments in `marc_config()` For specific 
#' examples, view the **See Also** section.
#' 
#' @returns A `ggplot2` `Scale` that configures a continuous x-axis.
#'
#' @seealso Other default scale functions: [`default_study_scale_y`],
#' [`default_study_scale_size`], [`default_summary_scale_y`].
#' 
#' Default label functions: [`default_label`], [`default_summary_title_label`], 
#' [`default_summary_mean_label`], [`default_summary_n_label`].
#' 
#' @export
#'
#' @examples
#' # Add additional white space to the lower (left) and upper (right) limits
#' # and decrease the number of breaks
#' scale_x_config <- marc_config(
#'   scale_x = default_scale_x(
#'     breaks = scales::breaks_extended(n = 8),
#'     expand = ggplot2::expansion(mult = c(0.25, 0.25)),
#'   )
#' )
#' 
#' plot_marc(viz_MA_data, config = scale_x_config)
#' 
#' # dev TODO another metric and its scale
default_scale_x <- function(
    breaks = scales::breaks_extended(n = 10),
    limits = \(x) c(-max(abs(x)), max(abs(x))),
    expand = ggplot2::expansion(mult = c(0.15, 0.15)),
    ...
) {
  ggplot2::scale_x_continuous(
    breaks = breaks,
    limits = limits,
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

# note: in docs mention this is recommended for 5x7in plot
default_study_scale_y <- function(
    breaks = scales::breaks_extended(n = 6),
    limits = \(y) c(0, max(abs(y))),
    expand = ggplot2::expansion(mult = c(0.15, 0.15)),
    ...
) {
  ggplot2::scale_y_continuous(
    breaks = breaks,
    limits = limits,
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

# can probably group a lot of these with their counterparts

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