# Adapted from mstATA 0.1.0 by Hong Chen (MIT License). See inst/COPYRIGHTS.
#' @title Plot Test Information Functions
#'
#' @description
#'
#' Plots test information functions (TIFs) aggregated at the module or
#' pathway level.
#'
#' The function supports both single-panel and multi-panel visualization
#' and automatically adjusts color and faceting to facilitate meaningful
#' comparisons across modules, pathways, and panels.
#'
#' @param assembled_panel
#' A \code{"mstATA_panel"} object returned by
#' \link{assembled_panel}(). All panels must share identical module and
#' pathway structure.
#' @param theta A numeric vector of ability values.
#' @param item_par_cols A named list defining the IRT parameter columns
#'   required for each supported model. The list names must exactly match
#'   the model identifiers specified in \code{items[[model_col]]}:
#'   \code{"1PL"}, \code{"RASCH"}, \code{"2PL"}, \code{"3PL"},
#'   \code{"4PL"}, \code{"GRM"}, \code{"MGRM"}, \code{"PCM"},
#'   \code{"GPCM"}, \code{"RSM"}, and \code{"NRM"}.
#'   Each list element is a character vector giving the column names
#'   that contain the required item parameters for
#'   the corresponding model.
#' @param model_col A character string specifying the column name in
#'   either \code{ItemsInModules} or \code{ItemsInPathways} data frames
#'   that indicates the IRT model used for each item.
#'   Values in this column must correspond to the supported
#'   model names:
#'   \code{"1PL"}, \code{"RASCH"}, \code{"2PL"}, \code{"3PL"},
#'   \code{"4PL"}, \code{"GRM"}, \code{"MGRM"}, \code{"PCM"},
#'   \code{"GPCM"}, \code{"RSM"}, or \code{"NRM"}.
#' @param D Scaling constant used in the IRT model. Default is D=1 (for logistic metric);
#'  D=1.702 yields approximately the normal metric.
#' @param unit The aggregation unit to display. Must be either
#'   \code{"module"} or \code{"pathway"}. Default is "module".
#' @param mode Plotting mode for multi-panel results. Must be either
#' \code{"within_panel"} or \code{"across_panel"}. Default is "within_panel".
#' @param legend Logical; whether to display the legend (default is TRUE).
#'
#' @details
#' For a single panel, information curves are colored by module or
#' pathway.
#'
#' For multiple panels, two visualization modes are supported:
#' \itemize{
#'   \item \code{"within_panel"}: curves are colored by module or pathway
#'   and faceted by panel.
#'   \item \code{"across_panel"}: curves are colored by panel and faceted
#'   by module or pathway.
#' }
#'
#' @return The plotted data, invisibly. Draws with base graphics.
#'
#' @export

plot_panel_tif <- function(assembled_panel,item_par_cols,model_col,D = 1,
                           theta = seq(-5,5,0.1),
                           unit = "module",
                           mode = "within_panel",
                           legend = TRUE) {
  if (!inherits(assembled_panel, "mstATA_panel")) {
    stop("Input 'assembled_panel' must be an object of class 'mstATA_panel'.",
         call. = FALSE)
  }
  unit <- match.arg(unit,choices = c("module", "pathway"))
  mode <- match.arg(mode,choices = c("auto", "within_panel", "across_panel"))

  first_panel <- assembled_panel[[1]]
  if (unit == "module") {
    which_module  <- sort(unique(first_panel$ItemsInModules$module_id))
    which_pathway <- NULL
  } else {
    which_module  <- NULL
    which_pathway <- sort(unique(first_panel$ItemsInPathways$pathway_id))
  }

  plot_df<-report_test_tif(assembled_panel,theta = theta,item_par_cols = item_par_cols,
                           model_col = model_col,D = D,
                           which_module = which_module,which_pathway = which_pathway)
  unit_id <- paste0(unit, "_id")


  ## ---- structural checks ----
  required_cols <- c("panel_id", unit_id, "theta", "information")
  missing <- setdiff(required_cols, names(plot_df))
  if (length(missing) > 0) {
    stop(
      "plot_tif(): missing required columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  n_panel <- length(unique(plot_df$panel_id))

  ## ---- aesthetics ----
  if (n_panel == 1) {
    color_var <- unit_id
    facet_var <- NULL
  } else if (mode == "within_panel") {
    color_var <- unit_id
    facet_var <- "panel_id"
  } else {
    color_var <- "panel_id"
    facet_var <- unit_id
  }
  if (!is.factor(plot_df[[unit_id]])) {
    plot_df[[unit_id]] <- factor(plot_df[[unit_id]])
  }
  ## ---- plot ----
  plot_curves(plot_df, "information", color_var, facet_var, "Information",
              if (color_var == "panel_id") "Panel" else unit, legend = legend)
}

