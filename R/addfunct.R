coeff.alpha <- function(responses){
  
  responses <- as.matrix(responses)
  
  n.items <- ncol(responses)
  n.persons <- nrow(responses)
  
  if(n.items < 2)
    stop("At least 2 items are required.")
  
  if(n.persons < 2)
    stop("At least 2 respondents are required.")
  
  if(anyNA(responses) || any(!is.finite(responses)))
    stop("Data must not contain missing or non-finite values.")
  
  x <- rowSums(responses)
  
  var.x <- var(x)
  var.y <- apply(responses, 2, var)
  
  if(var.x == 0)
    return(NA_real_)
  alpha <- (n.items/(n.items-1))*(1 - sum(var.y)/var.x)
  
  return(alpha)
}

KR20 <- function(responses) {
  
  responses <- as.matrix(responses)
  
  n.items <- ncol(responses)
  n.persons <- nrow(responses)
  
  if(n.items < 2 || n.persons < 2)
    stop("At least 2 items and 2 respondents are required.")
  
  if(anyNA(responses) || any(!is.finite(responses)))
    stop("Data must not contain missing or non-finite values.")
  
  if(!all(responses %in% c(0,1)))
    stop("KR-20 requires dichotomous items coded as 0 and 1.")
  
  p <- colMeans(responses)
  x <- rowSums(responses)
  
  var.x <- var(x)*(n.persons-1)/n.persons
  
  if(var.x == 0)
    return(NA_real_)
  
  rel <- (n.items/(n.items-1)) *
    (1-sum(p*(1-p))/var.x)
  
  return(rel)
}

KR21 <- function(responses) {
  
  responses <- as.matrix(responses)
  
  n <- ncol(responses)
  n.persons <- nrow(responses)
  
  if(n < 2 || n.persons < 2)
    stop("At least 2 items and 2 respondents are required.")
  
  if(anyNA(responses) || any(!is.finite(responses)))
    stop("Data must not contain missing or non-finite values.")
  
  if(!all(responses %in% c(0,1)))
    stop("KR-21 requires dichotomous items coded as 0 and 1.")
  
  p.bar <- mean(colMeans(responses))
  
  x <- rowSums(responses)
  
  var.x <- var(x)*(n.persons-1)/n.persons
  
  if(var.x == 0)
    return(NA_real_)
  
  rel <- (n/(n-1)) *
    (1-(n*p.bar*(1-p.bar))/var.x)
  
  return(rel)
}

