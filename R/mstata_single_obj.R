# Adapted from mstATA 0.1.0 by Hong Chen (MIT License). See inst/COPYRIGHTS.
#' @title Maximize or Minimize a Single Objective Term
#'
#' @description
#' This function compiles a **single-objective optimization problem** for MST
#' assembly. The optimization is to maximize or minimize a single linear score.
#'
#' \deqn{\max y}
#'
#' or
#'
#' \deqn{\min y}
#'
#' where \eqn{y = a^\top x}{y = a^\top x} is the linear objective term created by
#' \code{objective_term()}.
#'
#' @param x An object of class \code{mstATA_design} created by \code{mst_design()}.
#' @param single_term A single objective term created by \code{objective_term()}.
#' This function only accepts **one** objective term; supplying multiple
#' terms will result in an error.
#'
#' @details
#' **1. Overview**
#'
#' There is only one objective term, representing a linear score of the form
#' \eqn{a^\top x}{a^\top x}, constructed by \code{objective_term()}.
#'
#' Key characteristics for the objective term:
#'
#' (1) Categorical or Quantitative
#'
#' \itemize{
#'   \item **maximize or minimize the number of items belonging to a specific
#'         categorical level**, or
#'   \item **maximize or minimize the sum of quantitative item-level attribute
#'         values**, such as difficulty, discrimination, or item information
#'         function values.
#' }
#'
#' (2) Module-, Pathway- or Panel-level
#'
#' \itemize{
#'   \item \strong{"Module-level"} -- only items in a specified module contribute
#'         to the objective;
#'   \item \strong{"Pathway-level"} -- items in all modules belonging to one
#'         pathway contribute; and
#'   \item \strong{"Panel-level"} -- all item selections in the panel contribute.
#' }
#'
#' (3) Relative or Absolute Objective
#'
#' \itemize{
#'   \item \strong{Relative objective}: maximize/minimize \eqn{a^\top x}{a^\top x}.
#'
#'   \item \strong{Absolute deviation objective}: minimize the deviation from
#'         a specified target: \eqn{ |a^\top x - g|}{ |a^\top x - g|}, where \eqn{g}{g} is the target value.
#' }
#'
#' Examples include:
#'
#' \itemize{
#'   \item *Relative objective* -- "Maximize the number of items in category
#'         \eqn{c}{c} selected in Module 1."
#'   \item *Absolute objective* -- "Minimize the deviation between the test
#'         information at \eqn{\theta = 0}{\theta = 0} and the target value 15."
#' }
#'
#' @section Mathematical Formulation:
#'
#' Suppose the item pool contains (S - 1) stimulus-based item sets, indexed by
#' \eqn{s = 1, \ldots, S - 1}{s = 1, \ldots, S - 1}. Each stimulus has a designated pivot item,
#' indexed by \eqn{i^*_s}{i*s}. In addition, the pool contains a set of discrete
#' (non-stimulus-based) items, which are represented by a dummy stimulus
#' \eqn{s = S}{s = S} to allow a unified indexing scheme. Items belonging to stimulus
#' \eqn{s}{s} are indexed as \eqn{i_s = 1, 2, \ldots, I_s}{is = 1,2,...,Is}.
#'
#' Let \eqn{V_c^{item}}{V_c^{item}} denote the set of
#' items that belong to category c and
#' \eqn{q_{i_s}}{q_{i_s}} be the quantitative attribute value of item \eqn{i_s}{i_s}.
#'
#'
#' For absolute-deviation objectives, let \eqn{T}{T} be the target value and
#' \eqn{d}{d} be a non-negative deviation variable.
#'
#' Suppose there are M modules in an MST panel, Let \eqn{m = 1,\ldots,M}{m = 1,\ldots,M}
#' denote the module id.
#'
#' ## **1. Module-level Objective (Module \eqn{m}{m})**
#'
#' **(1a) Categorical attribute -- relative objective**
#'
#' \strong{Specification:} maximize or minimize the number of items from category \eqn{c}{c} in module \eqn{m}{m}.
#'
#' \deqn{
#'   \max/\min
#'   \sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m}.
#' }
#'
#'
#' **(1b) Quantitative attribute -- relative objective**
#'
#' \strong{Specification:} maximize or minimize the sum of item-level quantitative attribute values in module \eqn{m}{m}.
#'
#' \deqn{
#'   \max/\min
#'   \sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m}.
#' }
#'
#' **(1c) Categorical attribute -- absolute deviation objective**
#'
#' \strong{Specification:} minimize deviation between the number of items from
#' category \eqn{c}{c} in module \eqn{m}{m} and the target value \eqn{T}{T}.
#' \deqn{\min   d}
#'
#' subject to
#'
#' \deqn{\sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m} - T \le d}
#'
#' \deqn{T - \sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m} \le d}
#'
#'
#' **(1d) Quantitative attribute -- absolute deviation objective**
#'
#' \strong{Specification:} minimize deviation between the sum of item-level attribute values
#' and the target value \eqn{T}{T}.
#' \deqn{\min   d}
#'
#' subject to
#'
#' \deqn{\sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m}- T \le d}
#'
#' \deqn{T - \sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m} \le d}
#'
#'
#' ## **2. Pathway-level Objective (Pathway \eqn{r}{r})**
#'
#' Let \eqn{\mathcal{M}}{\mathcal{M}(r)} denote the set of modules belonging to pathway \eqn{r}{r}.
#'
#' **(2a) Categorical attribute -- relative objective**
#'
#' \deqn{
#'   \max/\min
#'   \sum_{m \in \mathcal{M}(r)} \sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m}
#' }
#'
#'
#' **(2b) Quantitative attribute -- relative objective**
#'
#' \deqn{
#'   \max/\min
#'   \sum_{m \in \mathcal{M}(r)} \sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m}
#' }
#'
#' **(2c) Categorical attribute -- absolute deviation objective**
#'
#' \deqn{\min   d}
#'
#' subject to
#'
#' \deqn{
#'   \sum_{m \in \mathcal{M}(r)}\sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m} - T \le d
#' }
#' \deqn{
#'  T - \sum_{m \in \mathcal{M}(r)}\sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m} \le d
#' }
#'
#'
#' **(2d) Quantitative attribute -- absolute deviation objective**
#'
#' \deqn{
#'   \min   d
#' }
#'
#' subject to
#'
#' \deqn{
#'   \sum_{m \in \mathcal{M}(r)} \sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m} - T \le d,
#' }
#' \deqn{
#'   T -\sum_{m \in \mathcal{M}(r)} \sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m} \le d,
#' }

#'
#'
#' ## **3. Panel-level Objective**
#'
#' **(3a) Categorical attribute -- relative objective**
#'
#' \deqn{
#'   \max/\min
#'   \sum_{m=1}^{M}
#'   \sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m}.
#' }
#'
#' **(3b) Quantitative attribute -- relative objective**
#'
#' \deqn{
#'   \max/\min
#'   \sum_{m=1}^{M} \sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m}.
#' }
#'
#' **(3c) Categorical attribute -- absolute deviation objective**
#'
#' \deqn{
#'   \min   d
#' }
#'
#' subject to
#'
#' \deqn{
#'   \sum_{m=1}^{M} \sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m} - T \le d,
#' }
#' \deqn{
#'  T - \sum_{m=1}^{M} \sum_{s=1}^S \sum_{i_s \in V_c^{item}} x_{i_s,m} \le d,
#' }
#'
#' **(3d) Quantitative attribute -- absolute deviation objective**
#'
#' \deqn{
#'   \min   d
#' }
#'
#' subject to
#'
#' \deqn{
#'   \sum_{m=1}^{M}\sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m} - T \le d,
#' }
#' \deqn{
#'   T - \sum_{m=1}^{M}\sum_{s=1}^S \sum_{i_s} q_{i_s} x_{i_s,m} \le d,
#' }
#'
#' Let \eqn{V_c^{stim}}{V_c^{stim}} denote the set of
#' stimuli that belong to category c and
#' \eqn{q_s}{q_s} be the quantitative attribute value of stimulus \eqn{s}{s}.
#'
#' **The Module-/Pathway-/Panel level requirements can also be related with stimulus-level categorical/quantitative requirements.**
#'
#' @return A list of class \code{"compiled_objective"}
#' \describe{
#'   \item{name}{A character vector indicating the specifications in each row of `A_binary`}
#'   \item{specification}{A \code{data.frame} summarizing the constraint specification, including
#'    the requirement name, attribute, constraint type, application level,
#'    operator, and the number of constraint rows generated.}
#'   \item{A_binary}{A sparse constraint matrix (class \code{"Matrix"}) for binary
#'   decision variables. Rows correspond to constraints; columns correspond to
#'   binary decision variables.}
#'   \item{A_real}{A sparse constraint matrix (class \code{"Matrix"}) for
#'   continuous decision variables. Must have the same number of rows as
#'   \code{A_binary}.}
#'   \item{operators}{A character vector of constraint operators, one per row of `A_binary`.}
#'   \item{d}{A numeric vector of right-hand-side values for the constraints.}
#'   \item{C_binary}{A numeric vector of objective coefficients for binary decision
#'   variables.}
#'   \item{C_real}{A numeric vector of objective coefficients for continuous
#'   decision variables.}
#'   \item{sense}{"min" or "max"}
#'   \item{decisionvar_name_new}{Character vector indicating the names of new decision variables, same length as `ncol(A_real)`.}
#'   \item{decisionvar_type_new}{A character vector of `"C"` (continuous), same length as `ncol(A_real)`.}
#'   \item{notes}{A list containing the strategy name, strategy arguments, and \code{y_bounds}.}
#' }
#' @examples
#' data("mini_itempool")
#'
#' test_mstATA <- mst_design(
#'   itempool        = mini_itempool,
#'   design          = "1-3-3",
#'   exclude_pathway = c("1-1-3", "1-3-1"),
#'   pathway_length  = 8
#' )
#'
#' # Example 1: relative objective for information at theta = 0 in the routing module
#' single_term <- objective_term(
#'   x             = test_mstATA,
#'   attribute     = "iif(theta=0)",
#'   cat_level         = NULL,
#'   applied_level = "Module-level",
#'   which_module  = 1,
#'   sense         = "max"
#' )
#' single_obj(x = test_mstATA, single_term = single_term)
#'
#' # Example 2: absolute objective for information at theta = 0 in the routing module
#' single_term <- objective_term(
#'   x             = test_mstATA,
#'   attribute     = "iif(theta=0)",
#'   cat_level         = NULL,
#'   applied_level = "Module-level",
#'   which_module  = 1,
#'   sense         = "min",
#'   goal = 10
#' )
#' single_obj(x = test_mstATA, single_term = single_term)
#' @export
#'
single_obj<-function(x,single_term){
  if (!inherits(x, "mstATA_design")) {
    stop("Input 'x' must be an object of class 'mstATA_design'.")
  }
  return(compile_objective(x = x,obj_set  = single_term,strategy = "single",strategy_args = list()))
}
