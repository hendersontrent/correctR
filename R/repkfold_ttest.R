#' Compute correlated t-statistic and p-value for repeated k-fold cross-validated results
#' @importFrom stats var pt
#' @param data \code{data.frame} of values for model A and model B over repeated k-fold cross-validation. Four named columns are expected: \code{"model"}, \code{"values"}, \code{"k"}, and \code{"r"}
#' @param n1 \code{integer} denoting train set size
#' @param n2 \code{integer} denoting test set size
#' @param k \code{integer} denoting number of folds used in k-fold
#' @param r \code{integer} denoting number of repeats of the k-fold procedure
#' @param tailed \code{character} denoting whether to perform a two-tailed or one-tailed test. Can be one of \code{"two"} or \code{"one"}. Defaults to \code{"two"}
#' @param greater value specifying which value in the \code{"model"} column is greater for the one-tailed test if \code{tailed = "one"}. Defaults to \code{NULL}
#' @details Values are paired across the two models within each combination of \code{"k"} and \code{"r"}. For the two-tailed test, differences are taken as the first minus the second model label in sorted order (factor level order for factors), so the result does not depend on the row order of \code{data}.
#' @return \code{data.frame} containing the test statistic and p-value
#' @references Nadeau, C., and Bengio, Y. Inference for the Generalization Error. Machine Learning 52, (2003).
#' @references Bouckaert, R. R., and Frank, E. Evaluating the Replicability of Significance Tests for Comparing Learning Algorithms. Advances in Knowledge Discovery and Data Mining. PAKDD 2004. Lecture Notes in Computer Science, 3056, (2004).
#' @author Trent Henderson
#' @export
#' @examples
#' # One value per model for each of 5 folds x 3 repeats
#' tmp <- data.frame(model = rep(c(1, 2), each = 15),
#'   values = c(stats::rnorm(15, mean = 0.6, sd = 0.1),
#'   stats::rnorm(15, mean = 0.4, sd = 0.1)),
#'   k = rep(rep(1:5, times = 3), times = 2),
#'   r = rep(rep(1:3, each = 5), times = 2))
#'
#' repkfold_ttest(data = tmp, n1 = 80, n2 = 20, k = 5, r = 3, tailed = "two")
#'

repkfold_ttest <- function(data, n1, n2, k, r, tailed = c("two", "one"), greater = NULL){

  # Arg checks

  tailed <- match.arg(tailed)
  '%ni%' <- Negate('%in%')

  if("model" %ni% colnames(data) || "values" %ni% colnames(data) || "k" %ni% colnames(data) || "r" %ni% colnames(data)){
    stop("data should contain at least four columns called 'model', 'values', 'k', and 'r'.")
  }

  if(!is.numeric(data$values) || !is.numeric(data$k) || !is.numeric(data$r)){
    stop("data should be a data.frame with only numerical values in columns 'values', 'k', and 'r'.")
  }

  if(!is.numeric(n1) || !is.numeric(n2) || !is.numeric(k) || !is.numeric(r) ||
     length(n1) != 1 || length(n2) != 1 || length(k) != 1 || length(r) != 1){
    stop("n1, n2, k, and r should all be integer scalars.")
  }

  if(length(unique(data$model)) != 2){
    stop("Column 'model' in data should only have two unique labels (one for each model to compare).")
  }

  if(tailed == "one"){
    if(is.null(greater) || length(greater) != 1 || !greater %in% unique(data$model)){
      stop("greater must correspond to a value in the 'model' column of data")
    }
  }

  #--------- Calculations ---------

  # Fix the direction of the differences once for the whole dataset so that
  # results do not depend on the row order of data

  if(tailed == "two"){
    models <- sort(unique(data$model))
    first <- models[1]
    second <- models[2]
  } else{
    first <- greater
    second <- setdiff(unique(data$model), greater)
  }

  # Pair values within each fold-repeat combination present in the data

  cells <- unique(data[, c("k", "r")])
  d <- c()

  for(i in seq_len(nrow(cells))){
    x <- data[which(data$k == cells$k[i] & data$r == cells$r[i]), ]
    a <- x$values[x$model == first]
    b <- x$values[x$model == second]

    if(length(a) != length(b)){
      stop(paste0("Both models should have the same number of values for each combination of 'k' and 'r'. Found ",
                  length(a), " and ", length(b), " values for k = ", cells$k[i], ", r = ", cells$r[i], "."))
    }

    d <- append(d, a - b)
  }

  if(sum(d, na.rm = TRUE) == 0){
    tmp <- data.frame(statistic = 0, p.value = 1)
    return(tmp)
  } else{
    statistic <- mean(d, na.rm = TRUE) / sqrt(stats::var(d, na.rm = TRUE) * ((1 / (k * r)) + (n2 / n1)))

    if(tailed == "two"){
      p.value <- 2 * stats::pt(-abs(statistic), (k * r) - 1)
    } else{
      p.value <- 1 - stats::pt(statistic, (k * r) - 1)
    }
  }

  tmp <- data.frame(statistic = statistic, p.value = p.value)
  return(tmp)
}
