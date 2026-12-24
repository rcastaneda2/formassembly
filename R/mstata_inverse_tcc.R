# Adapted from mstATA 0.1.0 by Hong Chen (MIT License). See inst/COPYRIGHTS.
#' @title Inverse test characteristic curve
#'
#' @description
#'
#' Computes the inverse Test Characteristic Curve (ITCC) by mapping each
#' possible observed total score to its corresponding estimated ability
#' value (\eqn{\theta}{\theta}). The inversion is performed numerically using a
#' dense theta grid and root-finding.
#'
#' The function supports mixed-format tests, including dichotomous
#' (e.g., 1PL, 2PL, 3PL, 4PL) and polytomous models
#' (e.g., GRM, PCM, GPCM, RSM, NRM), provided the required item parameters
#' are correctly specified in \code{item_par_cols}.
#'
#' For models with guessing (e.g., 3PL/4PL), scores below the lower
#' asymptote are handled using linear interpolation toward the lower
#' bound specified by \code{range_tcc}.
#'
#' @param items A data frame containing item metadata.
#'   Each row represents an item. The data frame must include a column
#'   specifying the item model (see \code{model_col}) and the parameter
#'   columns referenced in \code{item_par_cols}.
#' @param item_par_cols A named list defining the IRT parameter columns
#'   required for each supported model. The list names must exactly match
#'   the model identifiers specified in \code{items[[model_col]]}:
#'   \code{"1PL"}, \code{"RASCH"}, \code{"2PL"}, \code{"3PL"},
#'   \code{"4PL"}, \code{"GRM"}, \code{"MGRM"}, \code{"PCM"},
#'   \code{"GPCM"}, \code{"RSM"}, and \code{"NRM"}.
#'   Each list element is a character vector giving the column names
#'   in \code{items} that contain the required item parameters for
#'   the corresponding model.
#' @param model_col A character string specifying the column name in
#'   \code{items} that indicates the IRT model used for each item.
#'   Values in this column must correspond to the supported
#'   model names:
#'   \code{"1PL"}, \code{"RASCH"}, \code{"2PL"}, \code{"3PL"},
#'   \code{"4PL"}, \code{"GRM"}, \code{"MGRM"}, \code{"PCM"},
#'   \code{"GPCM"}, \code{"RSM"}, or \code{"NRM"}.
#' @param D Scaling constant used in the IRT model. Default is D=1 (for logistic metric);
#'  D=1.702 yields approximately the normal metric.
#' @param range_tcc A numeric vector of length two specifying the lower
#'   and upper bounds of the theta search interval. The estimated theta
#'   values are constrained within this range. Defaults to \code{c(-5, 5)}.
#' @param tol A numeric tolerance passed to the root-finding algorithm.
#'   Smaller values yield more precise solutions at increased
#'   computational cost. Default is 1e-4.
#'
#' @section Mathematical Formulation:
#'
#' Consider \eqn{I}{I} items are taken by an examinee. Let the score for item
#' \eqn{i}{i} be a discrete random variable \eqn{Y_i}{Y_i} taking values
#' \eqn{\{0, 1, \dots, m\}}{\{0, 1, \dots, m\}}, where \eqn{m}{m} is the maximum item score
#' for item i. Conditional on ability \eqn{\theta}{\theta}, item
#' responses are assumed to be locally independent, with category
#' probabilities
#'
#' \deqn{
#' \Pr(Y_i = k \mid \theta) = p_{ik}(\theta),k = 0,\dots,m.
#' }
#'
#' The expected score for item \eqn{i}{i} at ability level \eqn{\theta}{\theta} is
#'
#' \deqn{
#' E(Y_i \mid \theta) = \sum_{k=0}^{m} k  p_{ik}(\theta),
#' }
#'
#' and the expected total module score (the test characteristic curve) is
#'
#' \deqn{
#' T(\theta) = E(S \mid \theta)
#'   = \sum_{i=1}^{I} E(Y_i \mid \theta),
#' }
#'
#' where \eqn{S = \sum_{i=1}^{I} Y_i}{S = sum_{i=1}^I Y_i} denotes the total module score.
#'
#' Given a target score \eqn{s^\ast}{s*}, the inverse TCC problem is to find
#' \eqn{\hat{\theta}}{theta_hat} such that
#'
#' \deqn{
#' T(\hat{\theta}) = s^\ast.
#' }
#'
#' Because \eqn{T(\theta)}{T(\theta)} generally has no closed-form inverse, this
#' function evaluates \eqn{T(\theta)}{T(\theta)} on a grid of ability values using
#' ICCs. A root-finding algorithm is then used to solve
#'
#' \deqn{
#' T(\theta) - s^\ast = 0
#' }
#'
#' on a specified ability interval.
#'
#' \strong{3PL and Non-Invertible Scores}
#'
#' When items follow the three-parameter logistic (3PL) model with
#' guessing parameters \eqn{g_i > 0}{g_i > 0}, the TCC has a nonzero lower bound:
#' \deqn{
#'   \lim_{\theta \to -\infty} TCC(\theta)
#'   = \sum_{i=1}^I g_i = G.
#' }
#'
#' Therefore, any NC score \eqn{S < G}{S < G} cannot be obtained from the
#' TCC for any finite \eqn{\theta}{\theta}, and the inverse TCC is undefined
#' in the strict sense.
#'
#' To ensure a monotone score-to-theta mapping, the minimum
#' invertible NC score is defined as
#' \deqn{
#'   X = \lceil G \rceil,
#' }
#' the smallest integer strictly greater than the guessing floor.
#'
#' Let \eqn{\theta_{\min}}{\theta_{\min}} denote the lower bound of the restricted
#' ability range (given by `range_tcc[1]`), and let \eqn{\theta_X}{\theta_X}
#' denote the inverse-TCC solution corresponding to score \eqn{X}{X}.
#'
#' For any score \eqn{Y}{Y} such that \eqn{0 \le Y < X}{0 \le Y < X}, the ability
#' estimate is obtained by linear interpolation between
#' \eqn{(0, \theta_{\min}}{(0, \theta_{\min})} and \eqn{(X, \theta_X)}{(X, \theta_X)}:
#'
#' \deqn{
#'   \theta^*(Y)
#'   = \theta_{\min}
#'     + \frac{Y}{X}
#'       (\theta_X - \theta_{\min}).
#' }
#'
#' This construction:
#' \itemize{
#'   \item Preserves monotonicity of the score-to-theta function;
#'   \item Respects the lower bound imposed by guessing;
#'   \item Ensures continuity at \eqn{Y = X}{Y = X};
#'   \item Avoids artificial extrapolation of the TCC.
#' }
#'
#' Scores above the maximum attainable TCC value are mapped to
#' the upper bound `range_tcc[2]`.
#'
#'
#' @return
#' A data frame with two columns:
#' \describe{
#'   \item{sum.score}{All possible observed total scores.}
#'   \item{est.theta}{Estimated theta corresponding to each total score.}
#' }
#'
#' @examples
#' # Example 1: dichotomous items (guessing is not allowed)
#' items<-data.frame(discrimination = c(1,1),difficulty = c(-1,0),
#'                   model= rep("2PL",2))
#' inverse_tcc(items = items,
#'                  item_par_cols = list("2PL"=c("discrimination","difficulty")),
#'                  model_col = "model",range_tcc = c(-5,5))
#'
#' # Example 2: dichotomous items, (guessing is allowed)
#' items<-data.frame(discrimination = c(1,1),difficulty = c(-1,0),guessing = c(0.2, 0.2),
#'                   model= rep("3PL",2))
#' inverse_tcc(items = items,
#'                  item_par_cols = list("3PL"=c("discrimination","difficulty","guessing")),
#'                  model_col = "model", range_tcc = c(-5,5))
#'
#' # Example 3: polytomous items
#' items <- data.frame(alphaj = c(1.169,1.052,0.828,0.892,0.965),
#'                     betaj1 = c(-0.006,-2.405,-0.799,-1.148,-0.299),
#'                     betaj2 = c(0.487,1.125,0.764,-0.289,1.512),
#'                     model = rep("GRM",5))
#' inverse_tcc(items = items,
#'                  item_par_cols = list("GRM"=c("alphaj","betaj1","betaj2")),
#'                  model_col = "model", range_tcc = c(-5,5))
#'
#' # Example 4: dichotomous and polytomous items
#' items <- data.frame(discrimination = c(1,1,rep(NA,5)),
#'                     difficulty = c(-1,0,rep(NA,5)),
#'                     alphaj = c(rep(NA,2),1.169,1.052,0.828,0.892,0.965),
#'                     betaj1 = c(rep(NA,2),-0.006,-2.405,-0.799,-1.148,-0.299),
#'                     betaj2 = c(rep(NA,2),0.487,1.125,0.764,-0.289,1.512),
#'                     model = c(rep("2PL",2),rep("GRM",5)))
#' inverse_tcc(items = items,
#'                  item_par_cols = list("2PL"=c("discrimination","difficulty"),
#'                                       "GRM"=c("alphaj","betaj1","betaj2")),
#'                  model_col = "model", range_tcc = c(-5,5))
#'
#' @export

inverse_tcc <- function(items, item_par_cols, model_col, D = 1,
                             range_tcc = c(-5, 5),
                             tol = 1e-4) {
  names(item_par_cols)<-toupper(names(item_par_cols))
  if (!is.numeric(range_tcc) || length(range_tcc) != 2L || anyNA(range_tcc) ||
      range_tcc[1] >= range_tcc[2]) {
    stop("`range_tcc` must be a numeric length-2 vector with range_tcc[1] < range_tcc[2].",
         call. = FALSE)
  }
  if (!is.numeric(tol) || length(tol) != 1L || is.na(tol) || tol <= 0) {
    stop("`tol` must be a single positive numeric value.", call. = FALSE)
  }
  theta_grid<-seq(-7,7,0.005)
  icc_list<-compute_icc(items = items,item_par_cols = item_par_cols,
                        theta = theta_grid,model_col = model_col,
                        D = D)
  icc_example <- icc_list[[1]]
  max_score_vec <- apply(icc_example, 1, function(p) {
    nz <- which(p != 0)
    if (length(nz) == 0L) return(0L)
    max(nz) - 1L
  })
  max_score <- sum(max_score_vec)
  obs_score<- 0:max_score

  score_vec <- 0:(ncol(icc_example) - 1)
  tcc <- numeric(length(theta_grid))
  tcc <- vapply(icc_list,
    function(mat) sum(mat %*% score_vec),
    numeric(1)
  )
  # enforce weak monotonicity
  tcc <- cummax(tcc)
  # ---------- Fast bracket detection ----------
  theta_est <- numeric(length(obs_score))
  below_lower<-obs_score[obs_score<=min(tcc)]
  above_upper<-obs_score[obs_score>=max(tcc)]
  theta_est[above_upper+1] <- range_tcc[2]
  theta_est[below_lower+1]<-range_tcc[1]
  models <- toupper(items[[model_col]])
  ## compute the sum of guessing if guessing parameters exist
  if (all(models %in% c("3PL","4PL"))) {
    g_sum <- 0
    if ("3PL" %in% names(item_par_cols)) {
      idx <- items[[model_col]] == "3PL"
      g_sum <- g_sum + sum(items[idx, item_par_cols[["3PL"]][3]], na.rm = TRUE)
    }
    if ("4PL" %in% names(item_par_cols)) {
      idx <- items[[model_col]] == "4PL"
      g_sum <- g_sum + sum(items[idx, item_par_cols[["4PL"]][3]], na.rm = TRUE)
    }
    # minimum NC score greater than the sum of guessing
    X <- ceiling(g_sum)
    idx_X <- findInterval(X, tcc, rightmost.closed = TRUE)
    if (idx_X == 0) {
      theta_X <- range_tcc[1]
    } else if (idx_X >= length(theta_grid)) {
      theta_X <- range_tcc[2]
    } else {
      theta_X <- .invert_tcc_score(score = X,theta_grid = theta_grid,tcc = tcc, idx = idx_X,tol = tol)
    }
    below_guessing<-obs_score[obs_score<X]
    theta_min<-range_tcc[1]
    for(s in below_guessing){
      theta_est[s+1]<-theta_min + ( s/ X) * (theta_X - theta_min)
    }
    interior<-setdiff(obs_score,c(below_guessing,above_upper))
  }else{
    interior<-setdiff(obs_score,c(below_lower,above_upper))
  }

  theta_est[interior+1]<-.invert_tcc_scores(scores=interior,theta_grid=theta_grid,tcc=tcc,tol=tol,range_tcc=range_tcc)
  theta_est <- pmax(range_tcc[1],
                    pmin(range_tcc[2], theta_est))

  return(data.frame(sum.score = obs_score,est.theta = theta_est,row.names = NULL))
}

