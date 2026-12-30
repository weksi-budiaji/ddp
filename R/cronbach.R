#' Cronbach alpha 
#'
#' @description This function calculates the croncbach alpha.
#'
#' @param data A data set/ matrix  (\emph{see} \strong{Details}).
#'
#' @details The data set is a data frame/ matrix \emph{n x k}. The row is
#' the name of the respondent as many as \emph{n}, while the column is 
#' the variables/ items (\emph{k}).
#'
#' \deqn{\alpha = \frac{k}{k-1}
#' \left(1-\frac{\sum_{j=1}^{k}\sigma_j^2}
#' {\sigma_X^2}\right)}
#' 
#' where \eqn{k} is the number of items,
#' \eqn{\sigma_j^2} is the variance of item \eqn{j},
#' and \eqn{\sigma_X^2} is the variance of the total scores.
#' 
#' @return Function returns a list of cronbach alpha and cronbach alpha
#' if item deleted. The cronbach alpha if item deleted consisted of \emph{k}
#' rows indicating the index item if it is deleted.
#'
#' @author Weksi Budiaji \cr Contact: \email{budiaji@untirta.ac.id}
#' 
#' @importFrom stats var
#' 
#' @examples
#' #data simulation of 10 person 5 variables
#' set.seed(1)
#' dat <- matrix(sample(1:7,10*5, replace = TRUE), 10,5)
#' cronbach.alpha(dat)
#' 
#' @export

cronbach.alpha <- function(data) {
  
  if(!is.matrix(data) && !is.data.frame(data))
    stop("Data must be a matrix or data frame.")
  
  data <- as.matrix(data)
  
  if(!is.numeric(data))
    stop("All items must be numeric.")
  
  if(anyNA(data) || any(!is.finite(data)))
    stop("Data must not contain missing or non-finite values.")
  
  n <- nrow(data)
  k <- ncol(data)
  
  if(n < 2 || k < 3)
    stop("At least 2 respondents and 3 items are required.")
  
  if(is.null(colnames(data)))
    colnames(data) <- paste0("Item", 1:k)
  
  alpha <- coeff.alpha(data)
  val <- matrix(0,k,1)
  rownames(val) <- colnames(data)
  colnames(val) <- 'alpha'
  
  for (i in 1:k) {
    val[i,1] <- coeff.alpha(data[,-i, drop=FALSE])
  }
  result <- list(Cronbach.Alpha = alpha, Cronbach.alpha.if.item.deleted=val)
  
  return(result)
}